// SPDX-License-Identifier: BSD-3-Clause
//
// jit.cc — ORCv2 LLJIT runner for the pyc JIT path (-j flag).
//
// Takes TheModule (already built and verified by llvm_codegen_print_ir)
// and runs it in-process via LLVM's ORCv2 LLJIT engine.
//
// Key contracts:
//   • Moves TheModule / TheContext into a ThreadSafeModule (transfers
//     ownership; TheModule is null after this call).
//   • Resolves runtime symbols (GC_malloc, _CG_string_alloc, etc.) via
//     DynamicLibrarySearchGenerator — these must be exported by the pyc
//     binary (Makefile links pyc_runtime.o + -rdynamic for this).
//   • Runs the "main" wrapper (emitted by llvm_codegen_print_ir) in a
//     fork() so that exit() in the Python code doesn't kill pyc itself.
//
// Stage-2 REPL cache:
//   If llvm_jit_cache_path is set (by repl.cc), the compiled module is
//   serialized as LLVM bitcode before being handed to the JIT.  A later
//   run can skip FA+codegen entirely by calling llvm_jit_read_cache().

#include "llvm_internal.h"
#include "fail.h"

#include "llvm/Bitcode/BitcodeWriter.h"
#include "llvm/Bitcode/BitcodeReader.h"
#include "llvm/ExecutionEngine/Orc/LLJIT.h"
#include "llvm/ExecutionEngine/Orc/ThreadSafeModule.h"
#include "llvm/ExecutionEngine/Orc/ExecutionUtils.h"
#include "llvm/ExecutionEngine/Orc/CompileUtils.h"
#include "llvm/ExecutionEngine/JITLink/JITLink.h"
#include "llvm/ExecutionEngine/ObjectCache.h"
#include "llvm/ExecutionEngine/Orc/ObjectLinkingLayer.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Support/TargetSelect.h"

#include <cerrno>
#include <cstring>
#include <map>
#include <mutex>
#include <sys/wait.h>
#include <unistd.h>

// When non-empty, llvm_jit_execute() serializes TheModule here as LLVM
// bitcode before transferring it to the JIT.  Set by repl.cc; reset to
// '\0' after the write so a second call is a no-op.
char llvm_jit_cache_path[512] = {};

// Load a cached bitcode file into TheModule / TheContext.
// Returns true on success; false on any I/O or parse error (caller should
// fall back to the full FA+codegen pipeline).
// Whether TheModule came from llvm_jit_read_cache (already optimized).
static bool jit_module_from_cache = false;

bool llvm_jit_read_cache(const char *path) {
  auto mb = llvm::MemoryBuffer::getFile(path);
  if (!mb) return false;
  auto ctx = std::make_unique<llvm::LLVMContext>();
  auto mod = llvm::parseBitcodeFile((*mb)->getMemBufferRef(), *ctx);
  if (!mod) return false;
  TheContext = std::move(ctx);
  TheModule  = std::move(*mod);
  jit_module_from_cache = true;
  return true;
}

#ifdef USE_GC
namespace {
// The collector finds a built program's globals by itself (the data segments
// of the executable and its libraries), but not JIT memory. An object only a
// JIT global holds (a nullary constructor's one value) was collected, and its
// memory reused, at the first collection. So the writable data of all the
// code a JIT links is a root while the JIT holds it.
class GCRootsPlugin : public llvm::orc::ObjectLinkingLayer::Plugin {
 public:
  void modifyPassConfig(llvm::orc::MaterializationResponsibility &mr, llvm::jitlink::LinkGraph &,
                        llvm::jitlink::PassConfiguration &config) override {
    config.PostFixupPasses.push_back([this, &mr](llvm::jitlink::LinkGraph &g) -> llvm::Error {
      for (auto &sec : g.sections()) {
        if (!(static_cast<unsigned>(sec.getMemProt()) & static_cast<unsigned>(llvm::orc::MemProt::Write))) continue;
        if (sec.getMemLifetime() == llvm::orc::MemLifetime::NoAlloc) continue;
        llvm::jitlink::SectionRange r(sec);
        if (r.empty()) continue;
        char *b = r.getStart().toPtr<char *>(), *e = r.getEnd().toPtr<char *>();
        if (auto err = mr.withResourceKeyDo([&](llvm::orc::ResourceKey k) {
              std::lock_guard<std::mutex> hold(lock_);
              roots_[k].push_back({b, e});
            }))
          return err;
        GC_add_roots(b, e);
      }
      return llvm::Error::success();
    });
  }
  llvm::Error notifyFailed(llvm::orc::MaterializationResponsibility &mr) override {
    return mr.withResourceKeyDo([&](llvm::orc::ResourceKey k) { remove(k); });
  }
  // Asked before the memory is unmapped: the collector must not scan it then.
  llvm::Error notifyRemovingResources(llvm::orc::JITDylib &, llvm::orc::ResourceKey k) override {
    remove(k);
    return llvm::Error::success();
  }
  void notifyTransferringResources(llvm::orc::JITDylib &, llvm::orc::ResourceKey dst,
                                   llvm::orc::ResourceKey src) override {
    std::lock_guard<std::mutex> hold(lock_);
    auto it = roots_.find(src);
    if (it == roots_.end()) return;
    auto moved = std::move(it->second);
    roots_.erase(it);
    auto &to = roots_[dst];
    to.insert(to.end(), moved.begin(), moved.end());
  }

 private:
  void remove(llvm::orc::ResourceKey k) {
    std::lock_guard<std::mutex> hold(lock_);
    auto it = roots_.find(k);
    if (it == roots_.end()) return;
    for (auto &r : it->second) GC_remove_roots(r.first, r.second);
    roots_.erase(it);
  }
  std::mutex lock_;
  std::map<llvm::orc::ResourceKey, std::vector<std::pair<char *, char *>>> roots_;
};
}  // namespace
#endif

// False when this JIT can't tell the collector about its globals.
static bool jit_register_gc_roots(llvm::orc::LLJIT &jit) {
#ifdef USE_GC
  auto *layer = llvm::dyn_cast<llvm::orc::ObjectLinkingLayer>(&jit.getObjLinkingLayer());
  if (!layer) return false;
  layer->addPlugin(std::make_shared<GCRootsPlugin>());
#else
  (void)jit;
#endif
  return true;
}

// Run the module's `main` with argc/argv: the program's sys.argv.
static int llvm_jit_execute_impl(int argc, char **argv, bool do_fork) {
  // Ensure LLVM knows about the native target.  This is a no-op when the
  // full pipeline already called llvm_codegen_initialize(), and required
  // when the cache-hit path skips that function entirely.
  llvm::InitializeNativeTarget();
  llvm::InitializeNativeTargetAsmPrinter();
  llvm::InitializeNativeTargetAsmParser();

  // Build the LLJIT engine.  setNumCompileThreads(0) keeps compilation
  // single-threaded so forking afterward is safe (no live threads to
  // inherit in the child).
  auto jit_exp = llvm::orc::LLJITBuilder().setNumCompileThreads(0).create();
  if (!jit_exp)
    fail("JIT: %s", llvm::toString(jit_exp.takeError()).c_str());
  auto &jit = *jit_exp;
  if (!jit_register_gc_roots(*jit)) fail("JIT: no way to register its globals with the collector");

  // Expose all process symbols — GC (already linked into pyc), pyc_runtime
  // helpers (linked in via pyc_runtime.o + -rdynamic in Makefile).
  char prefix = jit->getDataLayout().getGlobalPrefix();
  auto gen = llvm::orc::DynamicLibrarySearchGenerator::GetForCurrentProcess(prefix);
  if (!gen)
    fail("JIT: DynamicLibrarySearchGenerator: %s", llvm::toString(gen.takeError()).c_str());
  jit->getMainJITDylib().addGenerator(std::move(*gen));

  // The module as the AOT path compiles it: optimized, which lowers the
  // coroutines a generator uses (ifa/211: LLJIT aborted on them, "Do not
  // know how to promote this operator's operand"). A module read back from
  // the REPL's cache was optimized before it was written.
  if (!jit_module_from_cache) {
    bool linked_runtime;
    llvm_optimize_module(false, &linked_runtime);
  }
  jit_module_from_cache = false;

  // Write bitcode cache before ownership is transferred (one-shot).
  if (llvm_jit_cache_path[0] && TheModule) {
    std::error_code ec;
    llvm::raw_fd_ostream os(llvm_jit_cache_path, ec, llvm::sys::fs::OF_None);
    if (!ec) llvm::WriteBitcodeToFile(*TheModule, os);
    llvm_jit_cache_path[0] = '\0';
  }

  // Transfer ownership of TheModule into the JIT.
  // After this call TheModule and TheContext are null — the .ll file
  // written by llvm_codegen_write_ir is the only remaining IR artifact.
  auto tsm = llvm::orc::ThreadSafeModule(std::move(TheModule), std::move(TheContext));
  if (auto err = jit->addIRModule(std::move(tsm)))
    fail("JIT addIRModule: %s", llvm::toString(std::move(err)).c_str());

  // Resolve the "main" entry point emitted by llvm_codegen_print_ir.
  auto sym = jit->lookup("main");
  if (!sym)
    fail("JIT lookup 'main': %s", llvm::toString(sym.takeError()).c_str());
  auto entry = sym->toPtr<int(*)(int, char **)>();

  if (!do_fork) {
    return entry(argc, argv);
  }

  // Fork so that exit() (or an abort/signal) from Python code doesn't
  // kill the pyc process.  The child inherits the JIT's mapped pages
  // copy-on-write and runs the entry directly.
  pid_t pid = fork();
  if (pid < 0)
    fail("JIT: fork() failed: %s", strerror(errno));
  if (pid == 0)
    exit(entry(argc, argv));

  int status = 0;
  if (waitpid(pid, &status, 0) < 0)
    fail("JIT: waitpid failed: %s", strerror(errno));
  // A signal is 128 + its number, as a shell reports it, so a caller can
  // say which (a crash is not an exit(1)).
  if (WIFEXITED(status)) return WEXITSTATUS(status);
  if (WIFSIGNALED(status)) return 128 + WTERMSIG(status);
  return 1;
}

int llvm_jit_execute(int argc, char **argv) { return llvm_jit_execute_impl(argc, argv, true); }

int llvm_jit_execute_in_process(int argc, char **argv) {
  return llvm_jit_execute_impl(argc, argv, false);
}

struct LLVMJitModule {
  // Before `jit`, so the JIT (which may compile through it) goes first.
  std::unique_ptr<llvm::ObjectCache> cache;
  std::unique_ptr<llvm::orc::LLJIT> jit;
  int (*entry)(int, char **) = nullptr;
};

// Where the next persistent compile writes its object ("" for nowhere), and
// the header the file starts with.
static std::string persistent_object_out, persistent_object_header;

void llvm_jit_set_persistent_object_out(const char *path, const char *header) {
  persistent_object_out = path ? path : "";
  persistent_object_header = header ? header : "";
}

namespace {
// Writes the object LLJIT compiles to `path`; never supplies one (a cached
// object is loaded whole, by llvm_jit_load_persistent_object).
class WriteObjectCache : public llvm::ObjectCache {
 public:
  WriteObjectCache(std::string path, std::string header) : path_(std::move(path)), header_(std::move(header)) {}
  void notifyObjectCompiled(const llvm::Module *, llvm::MemoryBufferRef obj) override {
    std::string tmp = path_ + ".tmp." + std::to_string(getpid());
    std::error_code ec;
    {
      llvm::raw_fd_ostream os(tmp, ec, llvm::sys::fs::OF_None);
      if (ec) return;
      os << header_;
      os.write(obj.getBufferStart(), obj.getBufferSize());
      if (os.has_error()) {
        os.clear_error();
        ec = std::make_error_code(std::errc::io_error);
      }
    }
    if (ec || std::rename(tmp.c_str(), path_.c_str()) != 0) llvm::sys::fs::remove(tmp);
  }
  std::unique_ptr<llvm::MemoryBuffer> getObject(const llvm::Module *) override { return nullptr; }

 private:
  std::string path_, header_;
};

// An LLJIT that resolves the process's own symbols (the meta primitives),
// compiling through `cache` when it is set.
std::unique_ptr<llvm::orc::LLJIT> make_persistent_jit(llvm::ObjectCache *cache) {
  llvm::InitializeNativeTarget();
  llvm::InitializeNativeTargetAsmPrinter();
  llvm::InitializeNativeTargetAsmParser();
  llvm::orc::LLJITBuilder builder;
  builder.setNumCompileThreads(0);
  if (cache) {
    builder.setCompileFunctionCreator(
        [cache](llvm::orc::JITTargetMachineBuilder jtmb)
            -> llvm::Expected<std::unique_ptr<llvm::orc::IRCompileLayer::IRCompiler>> {
          auto tm = jtmb.createTargetMachine();
          if (!tm) return tm.takeError();
          return std::make_unique<llvm::orc::TMOwningSimpleCompiler>(std::move(*tm), cache);
        });
  }
  auto jit_exp = builder.create();
  if (!jit_exp) {
    llvm::consumeError(jit_exp.takeError());
    return nullptr;
  }
  auto jit = std::move(*jit_exp);
  if (!jit_register_gc_roots(*jit)) return nullptr;
  char prefix = jit->getDataLayout().getGlobalPrefix();
  auto gen = llvm::orc::DynamicLibrarySearchGenerator::GetForCurrentProcess(prefix);
  if (!gen) {
    llvm::consumeError(gen.takeError());
    return nullptr;
  }
  jit->getMainJITDylib().addGenerator(std::move(*gen));
  return jit;
}
}  // namespace

LLVMJitModule *llvm_jit_load_persistent_object(const char *path, const char *header) {
  if (!path || !*path) return nullptr;
  auto mb = llvm::MemoryBuffer::getFile(path);
  if (!mb) return nullptr;
  llvm::StringRef data = (*mb)->getBuffer();
  llvm::StringRef want = header ? header : "";
  if (!data.starts_with(want) || data.size() == want.size()) return nullptr;
  auto obj = llvm::MemoryBuffer::getMemBufferCopy(data.substr(want.size()), path);
  auto jit = make_persistent_jit(nullptr);
  if (!jit) return nullptr;
  if (auto err = jit->addObjectFile(std::move(obj))) {
    llvm::consumeError(std::move(err));
    return nullptr;
  }
  auto sym = jit->lookup("main");
  if (!sym) {
    llvm::consumeError(sym.takeError());
    return nullptr;
  }
  auto mod = std::make_unique<LLVMJitModule>();
  mod->jit = std::move(jit);
  mod->entry = sym->toPtr<int (*)(int, char **)>();
  return mod.release();
}

LLVMJitModule *llvm_jit_compile_persistent() {
  llvm::InitializeNativeTarget();
  llvm::InitializeNativeTargetAsmPrinter();
  llvm::InitializeNativeTargetAsmParser();

  std::string out = std::move(persistent_object_out), header = std::move(persistent_object_header);
  persistent_object_out.clear();
  persistent_object_header.clear();
  if (!out.empty()) {
    // The object cache outlives the compile: the JIT module owns it.
    auto cache = std::make_unique<WriteObjectCache>(out, header);
    auto jit = make_persistent_jit(cache.get());
    if (jit) {
      auto mod = std::make_unique<LLVMJitModule>();
      mod->jit = std::move(jit);
      mod->cache = std::move(cache);
      if (!jit_module_from_cache) {
        bool linked_runtime;
        llvm_optimize_module(false, &linked_runtime);
      }
      jit_module_from_cache = false;
      auto tsm = llvm::orc::ThreadSafeModule(std::move(TheModule), std::move(TheContext));
      if (auto err = mod->jit->addIRModule(std::move(tsm)))
        fail("JIT addIRModule: %s", llvm::toString(std::move(err)).c_str());
      auto sym = mod->jit->lookup("main");
      if (!sym) fail("JIT lookup 'main': %s", llvm::toString(sym.takeError()).c_str());
      mod->entry = sym->toPtr<int (*)(int, char **)>();
      return mod.release();
    }
  }

  auto jit_exp = llvm::orc::LLJITBuilder().setNumCompileThreads(0).create();
  if (!jit_exp) fail("JIT: %s", llvm::toString(jit_exp.takeError()).c_str());

  auto mod = std::make_unique<LLVMJitModule>();
  mod->jit = std::move(*jit_exp);

  char prefix = mod->jit->getDataLayout().getGlobalPrefix();
  auto gen = llvm::orc::DynamicLibrarySearchGenerator::GetForCurrentProcess(prefix);
  if (!gen) fail("JIT: DynamicLibrarySearchGenerator: %s", llvm::toString(gen.takeError()).c_str());
  mod->jit->getMainJITDylib().addGenerator(std::move(*gen));

  if (!jit_module_from_cache) {
    bool linked_runtime;
    llvm_optimize_module(false, &linked_runtime);
  }
  jit_module_from_cache = false;

  auto tsm = llvm::orc::ThreadSafeModule(std::move(TheModule), std::move(TheContext));
  if (auto err = mod->jit->addIRModule(std::move(tsm)))
    fail("JIT addIRModule: %s", llvm::toString(std::move(err)).c_str());

  auto sym = mod->jit->lookup("main");
  if (!sym) fail("JIT lookup 'main': %s", llvm::toString(sym.takeError()).c_str());
  mod->entry = sym->toPtr<int (*)(int, char **)>();
  return mod.release();
}

int llvm_jit_call_persistent(LLVMJitModule *mod, int argc, char **argv) {
  if (!mod || !mod->entry) return 1;
  return mod->entry(argc, argv);
}

void llvm_jit_free_persistent(LLVMJitModule *mod) { delete mod; }
