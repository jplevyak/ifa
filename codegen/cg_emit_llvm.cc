// SPDX-License-Identifier: BSD-3-Clause
//
// cg_emit_llvm.cc — direct PNode → LLVM IR emitter.
//
// Parallel to cg.cc (C-text backend) but emits LLVM IR directly.
// Type info comes from IF1 Var->type Sym and Sym->has[] fields at
// emit time; a per-Fun Var* → llvm::Value* map (EmitCtx::var_map)
// binds operands.  Public entry: cg_emit_llvm() called from llvm.cc.
//
// Key contracts:
//   • Phi/phy targets get alloca slots (discover_phi_targets) so
//     cross-edge writes have stable storage across loop back-edges.
//   • Globals are always loaded fresh (value_for_var bypasses
//     var_map for GlobalVariables to avoid dominance violations).
//   • cfg_pred_index is rebuilt per function (emit_fun) so
//     emit_phi_moves selects the correct predecessor rval.
//   • For Code_IF with two live branches, interceding "edge" blocks
//     (t_edge / f_edge) are inserted as critical-edge splits so
//     phi/phy moves execute only on the taken branch.

#include <unordered_map>
#include "ifadefs.h"

#include "codegen/llvm_internal.h"
#include "codegen/codegen_common.h"
#include "codegen/llvm.h"
#include "builtin.h"  // sym_bool, sym_int32, sym_string, etc.
#include "fa.h"
#include "fun.h"
#include "pattern.h"  // MPosition + Position2int
#include "pdb.h"
#include "pnode.h"
#include "prim.h"
#include "sym.h"

#include <stdio.h>
#include <stdlib.h>
#include <string>
#include <vector>

#include "llvm/IR/MDBuilder.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/DerivedTypes.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/MDBuilder.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Type.h"
#include "llvm/IR/Verifier.h"

// See llvm.h.
cchar *(*llvm_codegen_display_path)(cchar *pathname) = nullptr;

namespace {

// -------------------------------------------------------------
// Type cache: Sym * → llvm::Type *.  Built lazily by visiting
// `s->has[]` once per struct; the recursion guard registers
// the partially-built llvm::StructType before walking fields
// so cycles resolve cleanly.
// -------------------------------------------------------------

Map<Sym *, llvm::Type *> g_sym_to_type;
Map<Sym *, llvm::StructType *> g_sym_to_struct;
Map<cchar *, llvm::GlobalVariable *> g_string_globals;
// Per-program globals: maps an IF1 Var (a module-level global)
// to its LLVM GlobalVariable.  Populated by Pass 0
// (`declare_globals`); read by emit_send and value_for_var
// to resolve global Var operands.
Map<Var *, llvm::GlobalVariable *> g_var_to_global;

llvm::Type *sym_to_llvm_type(Sym *s);

static llvm::Function *get_intrinsic_decl(llvm::Intrinsic::ID id) {
#if LLVM_VERSION_MAJOR >= 19
  return llvm::Intrinsic::getOrInsertDeclaration(TheModule.get(), id);
#else
  return llvm::Intrinsic::getDeclaration(TheModule.get(), id);
#endif
}

static llvm::Function *get_intrinsic_decl(llvm::Intrinsic::ID id,
                                          llvm::ArrayRef<llvm::Type *> tys) {
#if LLVM_VERSION_MAJOR >= 19
  return llvm::Intrinsic::getOrInsertDeclaration(TheModule.get(), id, tys);
#else
  return llvm::Intrinsic::getDeclaration(TheModule.get(), id, tys);
#endif
}

llvm::StructType *sym_to_llvm_struct(Sym *s) {
  if (!s) return nullptr;
  if (llvm::StructType *cached = g_sym_to_struct.get(s)) return cached;
  cchar *raw_name = s->name ? s->name :
                    (s->cg_string ? s->cg_string : "anon");
  char buf[160];
  snprintf(buf, sizeof(buf), "%s.%d", raw_name, s->id);
  llvm::StructType *st =
      llvm::StructType::getTypeByName(*TheContext, buf);
  if (!st) st = llvm::StructType::create(*TheContext, buf);
  g_sym_to_struct.put(s, st);
  if (st->isOpaque()) {
    std::vector<llvm::Type *> fields;
    // ifa/issues/030: class records carry a classtag header at
    // slot 0 (mirrors the C backend's `__pyc_tag` member). All
    // has-index -> struct-slot translations must go through
    // llvm_fld() so tagged structs shift by one.
    if (cg_has_classtag(s))
      fields.push_back(llvm::PointerType::getUnqual(*TheContext));
    // pyc issues/225: in the shared-offset plan's order; llvm_fld maps a
    // has-index to its entry.
    for (int k = 0; k < cg_layout_n(s); k++) {
      Sym *pad = nullptr;
      int hi = cg_layout_entry(s, k, &pad);
      if (hi == -2) {
        // pyc issues/225: the prefix ends; pad it to K bytes, the set's one
        // size, so the shared fields that follow sit at K in every class.
        llvm::StructType *tmp = llvm::StructType::get(*TheContext, fields, /*isPacked=*/false);
        const llvm::DataLayout &dl = TheModule->getDataLayout();
        uint64_t end = 0;
        if (!fields.empty()) {
          const llvm::StructLayout *sl = dl.getStructLayout(tmp);
          end = sl->getElementOffset((unsigned)fields.size() - 1) + dl.getTypeAllocSize(fields.back());
        }
        int K = cg_layout_tail_bytes(s);
        if ((int64_t)end > K) {
          fprintf(stderr, "fail: pyc shared layout: prefix of '%s' is %llu bytes, over %d\n", s->name ? s->name : "?",
                  (unsigned long long)end, K);
          exit(1);
        }
        fields.push_back(llvm::ArrayType::get(llvm::Type::getInt8Ty(*TheContext), (uint64_t)K - end));
        continue;
      }
      if (hi < 0) {
        llvm::Type *pt = sym_to_llvm_type(pad->type);
        fields.push_back(pt && !pt->isVoidTy() ? pt : llvm::PointerType::getUnqual(*TheContext));
        continue;
      }
      Sym *f = s->has[hi];
      // ifa/201: a member with no type does not exist (a slot nothing
      // reads, ifa/123; a field no contour typed, issues/055). It keeps
      // its index and takes no space: the C backend's `char eN[0]`, so
      // both backends lay a class out the same way.
      if (!f->type) {
        fields.push_back(llvm::ArrayType::get(llvm::Type::getInt8Ty(*TheContext), 0));
        continue;
      }
      llvm::Type *ft = sym_to_llvm_type(f->type);
      // Substitute opaque ptr for unsized / void fields.
      if (!ft || ft->isVoidTy()) {
        ft = llvm::PointerType::getUnqual(*TheContext);
      }
      fields.push_back(ft);
    }
    // issues/219: the "set" words, last (the C backend's `__pyc_set`), at
    // slot llvm_fld(s, s->has.n).
    if (int w = cg_unset_words(s)) fields.push_back(llvm::ArrayType::get(llvm::Type::getInt64Ty(*TheContext), w));
    st->setBody(fields, /*isPacked=*/false);
  }
  return st;
}

// ifa/issues/030: translate a has-index into the LLVM struct slot
// (tagged class records have the classtag at slot 0).
static inline int llvm_fld(Sym *s, int i) {
  int k = cg_layout_pos(s, i);  // pyc issues/225: the shared-offset plan
  return cg_has_classtag(s) ? k + 1 : k;
}

// ifa/201: does record `s` have member `i` in its emitted struct? One
// with no type is a zero-width placeholder: nothing may load or store it.
static inline bool llvm_member_exists(Sym *s, int i) { return cg_member_width(s, i) > 0; }

// ifa/issues/030: the per-class tag object. Only its ADDRESS
// matters (identity comparison at dispatch sites), so an internal
// i64 global per class FAMILY suffices (ifa/130 A3: cg_tag_name, one per
// class and its clones, not one per name); named as the C backend names it.
//
// issues/219: a descriptor is `{ i32 tag, ptr name, ptr cls }`, the C
// backend's _CG_TypeObject, because a class used as a value is the address
// of its family's class object (cg_class_object_name) and `type(x)` reads
// `cls` through the instance's tag.
static llvm::StructType *type_object_struct() {
  // Looked up in the current context, never cached: one process can build
  // several modules, each in its own context (ifa-test).
  if (llvm::StructType *t = llvm::StructType::getTypeByName(*TheContext, "_CG_TypeObject")) return t;
  llvm::Type *ptr = llvm::PointerType::getUnqual(*TheContext);
  return llvm::StructType::create(*TheContext, {llvm::Type::getInt32Ty(*TheContext), ptr, ptr}, "_CG_TypeObject");
}

llvm::Value *materialize_pyc_string(cchar *raw, int len);

static llvm::GlobalVariable *type_object_global(cchar *name, cchar *pyname, llvm::GlobalVariable *cls) {
  if (llvm::GlobalVariable *gv = TheModule->getNamedGlobal(name)) return gv;
  llvm::StructType *st = type_object_struct();
  llvm::GlobalVariable *gv = new llvm::GlobalVariable(*TheModule, st, /*isConstant=*/false,
                                                      llvm::GlobalValue::InternalLinkage, nullptr, name);
  // The name as a pyc string, so `__name__` of a class value is one load.
  llvm::Constant *nm = llvm::cast<llvm::Constant>(materialize_pyc_string(pyname ? pyname : "?", -1));
  gv->setInitializer(llvm::ConstantStruct::get(
      st, {llvm::ConstantInt::get(llvm::Type::getInt32Ty(*TheContext), 0), nm, cls ? (llvm::Constant *)cls : gv}));
  return gv;
}

static llvm::GlobalVariable *get_class_object_global(Sym *cls) {
  return type_object_global(cg_class_object_name(cls), cls->name, nullptr);
}

// The value of a builtin class (cg_builtin_class_id).
static llvm::Constant *builtin_class_constant(int id) {
  return llvm::ConstantExpr::getIntToPtr(llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), id),
                                         llvm::PointerType::getUnqual(*TheContext));
}

static llvm::GlobalVariable *get_classtag_global(Sym *cls) {
  Sym *c = cg_class_value_of(cls);
  return type_object_global(cg_tag_name(cls), cls && cls->name ? cls->name : "?",
                            c ? get_class_object_global(c) : nullptr);
}

// issues/048: the `{S, i8}` struct of a `{None, S}` value, one per S.
static Vec<llvm::Type *> g_nil_scalar_types;
static llvm::Type *nil_scalar_llvm_type(llvm::Type *sc) {
  llvm::Type *t = llvm::StructType::get(*TheContext, {sc, llvm::Type::getInt8Ty(*TheContext)});
  g_nil_scalar_types.set_add(t);
  return t;
}
static bool is_nil_scalar_llvm_type(llvm::Type *t) { return t && t->isStructTy() && g_nil_scalar_types.set_in(t); }

llvm::Type *sym_to_llvm_type(Sym *s) {
  if (!s) return llvm::Type::getVoidTy(*TheContext);
  if (llvm::Type *cached = g_sym_to_type.get(s)) return cached;
  llvm::Type *t = nullptr;

  // Predefined numerics.
  if (s->num_kind) {
    switch (s->num_kind) {
      case IF1_NUM_KIND_INT:
      case IF1_NUM_KIND_UINT:
        switch (s->num_index) {
          case IF1_INT_TYPE_1:
            t = llvm::Type::getInt1Ty(*TheContext); break;
          case IF1_INT_TYPE_8:
            t = llvm::Type::getInt8Ty(*TheContext); break;
          case IF1_INT_TYPE_16:
            t = llvm::Type::getInt16Ty(*TheContext); break;
          case IF1_INT_TYPE_32:
            t = llvm::Type::getInt32Ty(*TheContext); break;
          case IF1_INT_TYPE_64:
            t = llvm::Type::getInt64Ty(*TheContext); break;
        }
        break;
      case IF1_NUM_KIND_FLOAT:
        switch (s->num_index) {
          case IF1_FLOAT_TYPE_32:
            t = llvm::Type::getFloatTy(*TheContext); break;
          case IF1_FLOAT_TYPE_64:
            t = llvm::Type::getDoubleTy(*TheContext); break;
        }
        break;
    }
  }

  // `None | T` has T's representation, exactly as in the C backend
  // (assign_type_cg_strings_pass2 gives the 2-member nil SUM T's C type).
  // Every SUM used to become `ptr` here, so a {None, int64} argument was a
  // pointer under -b and an int64 in C, and `-x` in the builtin abs()
  // refused it ("op 27 unsupported for operand type _CG_int64",
  // shedskin_examples/pisang).
  // issues/048: `{None, S}` for a numeric S is S and a None flag, as the C
  // backend's _CG_opt<S> -- the same layout, `{S, i8}`.
  if (!t)
    if (Sym *sc = cg_nil_scalar(s)) t = nil_scalar_llvm_type(sym_to_llvm_type(sc));
  if (!t && s->type_kind == Type_SUM && s->has.n == 2) {
    Sym *other = s->has[0] == sym_nil_type ? s->has[1] : s->has[1] == sym_nil_type ? s->has[0] : nullptr;
    if (other && other != s) t = sym_to_llvm_type(other);
  }

  if (!t) {
    if (s == sym_void || s == sym_void_type) {
      // sym_void_type marks FA-unreachable/no-value results (the C
      // backend's `_CG_void_type = void*` placeholder that's declared
      // but never read/written). Mapping it to a real pointer type
      // here let void-typed dead-branch Vars poison the shared
      // alloca-slot union-find in discover_phi_targets: a dead var
      // could claim a phi-class's slot as 'ptr' before a live,
      // genuinely-int64 member of the same class got a chance to,
      // corrupting that live var's storage type (LLVM verifier
      // failure on otherwise-plain int arithmetic reached through a
      // loop). LLVM's void type makes discover_phi_targets' existing
      // `t->isVoidTy()` skip actually fire for these.
      t = llvm::Type::getVoidTy(*TheContext);
    } else if (s == sym_nil_type || s->is_symbol) {
      t = llvm::PointerType::getUnqual(*TheContext);
    } else if (s == sym_string ||
               (sym_string && sym_string->specializers.set_in(s)) ||
               s == sym_bytes ||
               (sym_bytes && sym_bytes->specializers.set_in(s))) {
      // pyc strings/bytes are typed char-ptrs (bytes shares str's exact
      // buffer layout, see sym_bytes registration in ifa/if1/ast.cc).
      t = llvm::PointerType::getUnqual(*TheContext);
    } else if (s->type_kind == Type_RECORD) {
      // pyc holds records by pointer.  The struct itself is
      // looked up via sym_to_llvm_struct; the value-shape
      // type is the wrapping ptr.
      (void)sym_to_llvm_struct(s);  // ensure struct is built
      t = llvm::PointerType::getUnqual(*TheContext);
    } else if (s->type_kind == Type_FUN && !s->fun && s->has.n) {
      // Closure: struct + ptr wrapper.
      (void)sym_to_llvm_struct(s);
      t = llvm::PointerType::getUnqual(*TheContext);
    } else {
      // Type_FUN with resolved fun, Type_REF, Type_PRIMITIVE,
      // and other Type_SUM cases → opaque ptr.
      t = llvm::PointerType::getUnqual(*TheContext);
    }
  }

  g_sym_to_type.put(s, t);
  return t;
}

// -------------------------------------------------------------
// Per-Fun emit context: Var * → llvm::Value *.
// -------------------------------------------------------------

struct EmitCtx {
  FA *fa;
  Fun *fn;
  llvm::Function *llvm_fn;
  Map<Var *, llvm::Value *> var_map;
  // ifa/issues/181: the call result emit_send_call is producing, and
  // whether put_result ever stored it.
  Var *watch_result = nullptr;
  bool watch_result_put = false;
  // Phi-target Vars get an alloca slot in the entry block so
  // cross-edge writes have a stable storage location.  Without
  // this, SSA-bind alone can't carry values across loop back-edges
  // or if/else joins — every loop body sees the initial value
  // forever.  When a Var has an entry in alloca_map,
  // value_for_var emits a load, put_result emits a store, and
  // emit_phi_moves writes via store.
  Map<Var *, llvm::AllocaInst *> alloca_map;
  Map<PNode *, llvm::BasicBlock *> label_bb;
  llvm::Value *coro_id = nullptr;
  llvm::Value *coro_hdl = nullptr;
  llvm::BasicBlock *coro_suspend_bb = nullptr;
  llvm::BasicBlock *coro_destroy_bb = nullptr;
  // issues/014 (LLVM backend): is_generator's side channel for the
  // yielded/sent value -- see gen_state_struct_type() below for why
  // this can't just be the coroutine's own LLVM promise.
  llvm::Value *gen_state = nullptr;
  // issues/022 (LLVM backend): is_async's side channel -- see
  // async_state_struct_type() below.
  llvm::Value *async_state = nullptr;
};

// issues/014 (LLVM backend): a Python generator's coroutine body is
// an LLVM coroutine (llvm.coro.* intrinsics), same family async/await
// already uses successfully (verified: async_simple.py/async_suspend.py
// pass on -b). But unlike C++20 coroutines -- where
// std::coroutine_handle<promise_type>::promise() lets *any* code
// holding a handle reach a typed promise object -- LLVM's
// llvm.coro.promise intrinsic only resolves to a real frame offset
// when CoroSplit processes the *defining* coroutine function itself;
// it can't be used from a separately-compiled, generic C runtime
// helper (pyc_runtime.c) that only has an opaque int64 handle, no
// compile-time link to any particular coro.id. So instead of relying
// on the coroutine frame's own (inaccessible-from-outside) storage,
// pyc allocates a small heap struct alongside the raw LLVM coroutine
// handle -- {coro_hdl, value, sent, done, retval} -- and that struct's
// address (not the raw coro.begin handle) is what flows through
// Python as __pyc_generator__.handle. _CG_generator_advance/_CG_
// generator_send/_CG_generator_value (pyc_runtime.c) read/write this struct directly with ordinary field
// access, then resume the real coroutine via the same raw vtable-call
// convention _CG_resume_coro already uses for async. GC_malloc
// zero-initializes, so only coro_hdl needs an explicit store at
// allocation time.
//
// issues/014: `retval` holds the generator's `return value`
// (StopIteration.value in real Python) -- for both a bare/fall-
// through exit (gen_fun_pyda's int64 placeholder) and an explicit
// `return X` (X itself); both already flow a real value through
// fn->ret at the IF1 level (only the bare case needed FA-type-
// anchoring help), so the P_prim_reply epilogue below stores
// whichever one applies uniformly, mirroring the C backend's
// _CG_Generator::promise_type::return_value.
static llvm::StructType *gen_state_struct_type() {
  if (llvm::StructType *st =
          llvm::StructType::getTypeByName(*TheContext, "_CG_gen_state"))
    return st;
  llvm::StructType *st =
      llvm::StructType::create(*TheContext, "_CG_gen_state");
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  st->setBody({ptr_ty, i64, i64, i64, i64}, /*isPacked=*/false);
  return st;
}

enum GenStateField { GenState_CoroHdl = 0, GenState_Value = 1, GenState_Sent = 2, GenState_Done = 3, GenState_RetVal = 4 };

// Adjust an integer value to `want`'s width. Widening FROM i1 ZERO-extends;
// everything else keeps the signed behaviour it had.
//
// i1 is only ever `bool` in this codegen, and it is an unsigned 0/1 value, so
// sign-extending True (i1 1) yields all-ones = -1. emit_convert already
// documented that rule and applied it at ITS site -- but six other places
// adjust integer width with a bare CreateSExt/CreateSExtOrTrunc, and a bool
// reaching any of them came out as -1. The visible symptom was that bool
// arithmetic was wrong on this backend and right on the C one:
//
//     def gt(a, b): return a > b
//     def add2(p, q): return p + q
//     print(add2(gt(3, 2), gt(3, 2)))   # C and CPython: 2.  LLVM: 0
//     print(add2(gt(2, 3), gt(3, 2)))   # C and CPython: 1.  LLVM: -1
//
// which is `1 + (-1)` and `0 + (-1)`: the binary-op operand promotion below
// sign-extended the i1. It only surfaced once bool gained its int-subtype
// arithmetic (__pyc__/00_runtime.py) and made the path reachable; with a
// constant receiver the branch folds and no runtime bool is ever widened,
// which is why the small repros all passed.
//
// This exists as one helper so those sites cannot drift apart again.
static llvm::Value *int_width_cast(llvm::Value *v, llvm::Type *want) {
  if (!v || !want || v->getType() == want) return v;
  if (!v->getType()->isIntegerTy() || !want->isIntegerTy()) return v;
  if (v->getType()->isIntegerTy(1) && want->getIntegerBitWidth() > 1)
    return Builder->CreateZExtOrTrunc(v, want);
  return Builder->CreateSExtOrTrunc(v, want);
}

// A value stored into a slot (an alloca, a global, a record field) whose
// LLVM type differs from the value's. C converts by assignment; this is
// the same set of conversions. ifa/200 A5: without the int<->float arms a
// `{int, float}` MOVE stored an i64's bits into a double slot, so `1`
// read back as 5e-324 where the C backend prints 1.0.
static llvm::Value *slot_store_cast(llvm::Value *v, llvm::Type *want);

// issues/048: a value crossing into or out of a `{None, S}` struct. Into it:
// a scalar is `{S, 0}`; a pointer can only be None, `{0, 1}`. Out of it to a
// scalar: the value field, which the analysis reads only where the value is
// not None (a dispatch's scalar arm, an `is None` arm). Null when neither
// side is such a struct, or for a conversion that has no meaning (to a
// pointer: a None arm passes null itself), so the caller's own rules apply.
static llvm::Value *nil_scalar_adapt(llvm::Value *v, llvm::Type *want) {
  if (!v || !want) return nullptr;
  llvm::Type *have = v->getType();
  if (have == want) return nullptr;
  if (is_nil_scalar_llvm_type(want)) {
    llvm::StructType *st = llvm::cast<llvm::StructType>(want);
    llvm::Type *sc = st->getElementType(0), *i8 = st->getElementType(1);
    // ifa/218: {None, S} to {None, U}: the flag as it is, the value
    // converted (the C backend's converting _CG_opt constructor).
    if (is_nil_scalar_llvm_type(have)) {
      llvm::Value *val = slot_store_cast(Builder->CreateExtractValue(v, 0), sc);
      llvm::Value *r = Builder->CreateInsertValue(llvm::UndefValue::get(st), val, 0);
      return Builder->CreateInsertValue(r, Builder->CreateExtractValue(v, 1), 1);
    }
    if (have->isPointerTy())
      return llvm::ConstantStruct::get(st, {llvm::Constant::getNullValue(sc), llvm::ConstantInt::get(i8, 1)});
    if (have->isIntegerTy() || have->isFloatingPointTy()) {
      llvm::Value *r = Builder->CreateInsertValue(llvm::UndefValue::get(st), slot_store_cast(v, sc), 0);
      return Builder->CreateInsertValue(r, llvm::ConstantInt::get(i8, 0), 1);
    }
    return nullptr;
  }
  if (is_nil_scalar_llvm_type(have) && (want->isIntegerTy() || want->isFloatingPointTy()))
    return slot_store_cast(Builder->CreateExtractValue(v, 0), want);
  // A read the analysis proved None (ifa/217), as the C backend's
  // `_CG_opt::operator void *`.
  if (is_nil_scalar_llvm_type(have) && want->isPointerTy())
    return llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(want));
  return nullptr;
}

static llvm::Value *slot_store_cast(llvm::Value *v, llvm::Type *want) {
  if (!v || !want) return v;
  llvm::Type *have = v->getType();
  if (have == want) return v;
  if (llvm::Value *a = nil_scalar_adapt(v, want)) return a;
  if (have->isPointerTy() && want->isPointerTy()) return v;  // opaque pointers
  if (have->isIntegerTy() && want->isIntegerTy()) return int_width_cast(v, want);
  if (have->isIntegerTy() && want->isFloatingPointTy())
    return have->isIntegerTy(1) ? Builder->CreateUIToFP(v, want) : Builder->CreateSIToFP(v, want);
  if (have->isFloatingPointTy() && want->isIntegerTy()) return Builder->CreateFPToSI(v, want);
  if (have->isFloatingPointTy() && want->isFloatingPointTy()) return Builder->CreateFPCast(v, want);
  if (have->isPointerTy() && want->isIntegerTy()) return Builder->CreatePtrToInt(v, want);
  if (have->isIntegerTy() && want->isPointerTy()) return Builder->CreateIntToPtr(v, want);
  return v;
}

static llvm::Value *gen_state_field(EmitCtx &ctx, GenStateField field) {
  return Builder->CreateStructGEP(gen_state_struct_type(), ctx.gen_state, (unsigned)field);
}

// issues/022 (LLVM backend): an `async def` function's side channel,
// same rationale as gen_state_struct_type above (no promise reachable
// from outside the defining coroutine's own IR) -- {coro_hdl, value,
// awaiter, done}. `value` is the async function's *return* value
// (what `await EXPR` evaluates to once EXPR's coroutine finishes) --
// there's no yield/sent pair here, just a single result. `awaiter` is
// the async_state pointer of whichever coroutine is currently
// `await`ing THIS one (null if none, e.g. a bare top-level
// `main()`/`_CG_run_coro(...)` call with nothing awaiting it) --
// P_prim_await sets it on the AWAITED coroutine right before handing
// it to the event loop; the is_async P_prim_reply epilogue reads it
// on completion to wake whoever's waiting. This is what was missing
// before this fix: the raw llvm.coro.* intrinsics have no built-in
// awaiter protocol the way C++20 coroutines do (an await_suspend that
// returns a handle triggers the language's own symmetric transfer,
// and a promise's `awaiter` field plus final_suspend chains the
// wakeup automatically) -- P_prim_await used to just suspend the
// awaiting coroutine and return, with nothing anywhere resuming the
// awaited one OR re-scheduling the awaiter once it's done. Chaining
// through the EXISTING event loop (_CG_event_loop_spawn/_CG_event_
// loop_run, already used for real I/O awaits like
// __pyc_net_wait_read__) sidesteps hand-rolling LLVM's symmetric-
// transfer (musttail-based) pattern, at the cost of one extra
// ready-queue round-trip per await compared to true symmetric
// transfer -- correct and far lower-risk than a hand-rolled tail-call
// chain given how easy this session's LLVM-coroutine work has shown
// it is to introduce subtle miscompiles at this level.
static llvm::StructType *async_state_struct_type() {
  if (llvm::StructType *st =
          llvm::StructType::getTypeByName(*TheContext, "_CG_async_state"))
    return st;
  llvm::StructType *st =
      llvm::StructType::create(*TheContext, "_CG_async_state");
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  st->setBody({ptr_ty, i64, ptr_ty, i64}, /*isPacked=*/false);
  return st;
}

enum AsyncStateField { AsyncState_CoroHdl = 0, AsyncState_Value = 1, AsyncState_Awaiter = 2, AsyncState_Done = 3 };

// Takes an explicit base pointer (not just ctx.async_state) -- unlike
// gen_state_field, P_prim_await needs to read/write fields of the
// AWAITED coroutine's async_state, not just the currently-emitting
// function's own.
static llvm::Value *async_state_field(llvm::Value *base, AsyncStateField field) {
  return Builder->CreateStructGEP(async_state_struct_type(), base, (unsigned)field);
}

// emit_phy_moves/emit_phi_moves are called by emit_block_terminator but defined later.
void emit_phy_moves(EmitCtx &ctx, PNode *pn, int isucc);
void emit_phi_moves(EmitCtx &ctx, PNode *pn, int isucc);

// Reset per-program state so type caches don't leak across compiles.

void reset_state() {
  g_sym_to_type.clear();
  g_sym_to_struct.clear();
  g_string_globals.clear();
  g_var_to_global.clear();
}

// Pass 0: declare module-level globals.  Parallel to cg.cc's
// `<type> gN;` declarations.  Walks live non-constant non-fun Vars;
// the materialized
// emitter's globals pre-declaration pass.
//
// `collect_types_and_globals` (fa.h:550) walks fa and
// populates the `globals` vector with module-level Vars.
// For each that's a live, non-constant, non-fun Var, we
// emit an `llvm::GlobalVariable` with private internal
// linkage and zero (null ptr / 0) initializer.
//
// Then the per-Fun emit reads these via
// `g_var_to_global` when value_for_var sees a global Var.
void declare_globals(FA *fa) {
  Vec<Sym *> typesyms;
  Vec<Var *> globals;
  collect_types_and_globals(fa, typesyms, globals);
  // One LLVM global per global SYM. This used to reuse any existing
  // global with the same NAME, so two modules' `SEARCH` (minilight's
  // camera, scene and triangle each compile their own pattern) or `VALUE`
  // became one slot: whichever module initialized last won, and
  // camera's 3-group pattern parsed with scene's 2 groups. A name is not
  // identity (AGENTS.md); LLVM uniquifies a repeated name itself.
  std::unordered_map<Sym *, llvm::GlobalVariable *> sym_global;
  for (Var *v : globals) {
    if (!v || !v->live || !v->sym) continue;
    Sym *s = v->sym;
    // Constants don't need a global slot — they're inlined
    // via value_for_var.
    if (s->is_constant) continue;
    // Fun references aren't stored in globals at LLVM level.
    if (s->is_fun) continue;
    // Skip symbol Syms and nil — they're constants in disguise.
    if (s == sym_nil_type) continue;
    if (s->is_symbol) continue;
    if (!v->type) continue;
    llvm::Type *t = sym_to_llvm_type(v->type);
    if (!t) continue;
    cchar *name = cg_get_string(v);
    // A program variable's name is not a C identifier's: `g.` keeps it out
    // of the namespace the runtime and libm externs live in. A global named
    // `sqrt` (`from math import sqrt`) used to take `@sqrt`, and LLVM then
    // renamed the libm extern declared after it to `@sqrt.4`, which does not
    // link; getOrInsertFunction("abort") would have returned the variable.
    std::string final_name = "g.";
    if (name && name[0]) {
      final_name += name;
    } else if (s->name && s->name[0] && strchr(s->name, ' ') == nullptr) {
      final_name += s->name;
    } else {
      final_name += std::to_string(v->id);
    }
    // The same global Sym reached through another Var: same slot.
    auto existing = sym_global.find(s);
    if (existing != sym_global.end()) {
      g_var_to_global.put(v, existing->second);
      continue;
    }
    llvm::Constant *init = nullptr;
    if (t->isPointerTy()) {
      init = llvm::ConstantPointerNull::get(
          llvm::cast<llvm::PointerType>(t));
    } else if (t->isIntegerTy()) {
      init = llvm::ConstantInt::get(t, 0);
    } else if (t->isFloatingPointTy()) {
      init = llvm::ConstantFP::get(t, 0.0);
    } else {
      // Zero, as a C global is (and so nothing reads undef from it).
      init = llvm::Constant::getNullValue(t);
    }
    llvm::GlobalVariable *gv = new llvm::GlobalVariable(
        *TheModule, t, /*isConstant=*/false,
        llvm::GlobalValue::InternalLinkage, init, final_name);
    g_var_to_global.put(v, gv);
    sym_global[s] = gv;
  }
}

// (emit_main_prelude logic is inlined into cg_emit_llvm below
// since it needs cg_alloc which is declared later.)

// -------------------------------------------------------------
// Operand lookup helpers — mirror cg.cc's `cg_get_string(v)`
// idiom.  Read sites consult `ctx.var_map`; for is_constant
// Syms with an Immediate, materialize the LLVM constant
// inline.  Write sites bind the produced llvm::Value via
// `put_result`.
// -------------------------------------------------------------

// Build (or fetch from cache) a pyc-layout string global:
// `{ i64 len, [N x i8] body }` packed.  Returns a GEP to
// the first body byte.  Length is at offset -8 from that ptr.
// `len`: true byte length of `raw` (ifa/issues/070) -- -1 (default)
// means "unknown, fall back to strlen(raw)". Without an explicit
// length, `std::string text = raw;` below (the NUL-terminated
// constructor) truncates a literal constant that contains an embedded
// NUL from a \x00/\0 escape, same failure mode the C backend had via
// _CG_String's strlen(). Real literal-constant callers (below) now
// pass the Sym's imm.v_len; the one caller building purely synthetic,
// always-NUL-free text (a "<class 'Foo'>"-style repr) is left on the
// strlen() fallback since it has no Immediate to source a length from.
llvm::Value *materialize_pyc_string(cchar *raw, int len = -1) {
  if (!raw) raw = "";
  if (llvm::GlobalVariable *cached = g_string_globals.get(raw)) {
    llvm::StructType *sty =
        llvm::cast<llvm::StructType>(cached->getValueType());
    llvm::Type *i32_ty = llvm::Type::getInt32Ty(*TheContext);
    return Builder->CreateInBoundsGEP(
        sty, cached,
        { llvm::ConstantInt::get(i32_ty, 0),
          llvm::ConstantInt::get(i32_ty, 1),
          llvm::ConstantInt::get(i32_ty, 0) });
  }
  // The constant is the string's value: a frontend strips its quotes. This
  // used to strip a surrounding pair itself, which printed pyc's '"hi"' as hi.
  std::string text = (len >= 0) ? std::string(raw, (size_t)len) : std::string(raw);
  llvm::Type *i64_ty = llvm::Type::getInt64Ty(*TheContext);
  llvm::Constant *cdata =
      llvm::ConstantDataArray::getString(*TheContext, text);
  llvm::StructType *sty = llvm::StructType::get(
      *TheContext, { i64_ty, cdata->getType() },
      /*isPacked=*/true);
  llvm::Constant *init = llvm::ConstantStruct::get(
      sty,
      { llvm::ConstantInt::get(i64_ty, (uint64_t)text.size()),
        cdata });
  llvm::GlobalVariable *gv = new llvm::GlobalVariable(
      *TheModule, sty, /*isConstant=*/true,
      llvm::GlobalValue::PrivateLinkage, init, ".str.lit");
  g_string_globals.put(raw, gv);
  llvm::Type *i32_ty = llvm::Type::getInt32Ty(*TheContext);
  return Builder->CreateInBoundsGEP(
      sty, gv,
      { llvm::ConstantInt::get(i32_ty, 0),
        llvm::ConstantInt::get(i32_ty, 1),
        llvm::ConstantInt::get(i32_ty, 0) });
}

static llvm::Value *fun_identity_token(Sym *f);
static Sym *fun_sym_for_var(Var *v);

// A function value in a function cloned per contour: when `in` calls ONE
// clone of `f` (the clones of a function share its Sym, and `f->fun` is
// one of them), the value is that clone, the one this contour's own
// calls of it reach -- not whichever clone `f->fun` is. A front end that
// passes a function to C (langwb's thread spawn, which calls its runner)
// needs the clone that matches the contour. Only there: a value the program
// itself compares, to choose what to call, must be one address wherever it
// was taken (pyc issues/260). nullptr: no such clone.
static bool external_call_args = false;  // emitting a registered primitive's operands
static llvm::Value *fun_clone_called_in(Fun *in, Sym *f) {
  if (!in || !f || !f->fun) return nullptr;
  Fun *pick = nullptr;
  for (int i = 0; i < in->calls.n; i++) {
    if (!in->calls.v[i].key || !in->calls.v[i].value) continue;
    for (Fun *x : *in->calls.v[i].value) {
      if (!x || x->sym != f || !x->live || !x->cg_string) continue;
      if (pick && pick != x) return nullptr;  // two clones: no one choice
      pick = x;
    }
  }
  if (!pick || pick == f->fun) return nullptr;
  return TheModule->getFunction(pick->cg_string);
}

llvm::Value *value_for_var(EmitCtx &ctx, Var *v) {
  if (!v) return nullptr;
  // A Var typed by ONE function holds that function (see the ifa/210 rule
  // below), whatever slot it has. Asked first, because a phi target's slot
  // is filled by the moves into it, and a move from a formal typed by a
  // function -- left out of the signature -- stored nothing: after
  // list.__setitem__'s bounds check (issues/179) renamed `value`, the list
  // stored null for `d = {"a": f}`, and the call through it trapped.
  if (v->type && v->type->is_fun)
    if (Sym *fs = fun_sym_for_var(v))
      if (fs->fun) {
        if (llvm::Value *c = external_call_args ? fun_clone_called_in(ctx.fn, fs) : nullptr) return c;
        return fun_identity_token(fs);
      }
  // issues/219: a class used as a value is its class object's address,
  // whether the Var names the class or FA folded it to one.
  if (v->sym && (v->sym->type_kind == Type_RECORD || v->sym->is_meta_type))
    if (Sym *c = cg_class_value_of(v->sym)) return get_class_object_global(c);
  if (Sym *k = get_constant(v))
    if (k->is_meta_type)
      if (Sym *c = cg_class_value_of(k)) return get_class_object_global(c);
  if (int id = cg_builtin_class_id(v)) return builtin_class_constant(id);
  // The None value itself is a constant, whatever its Var's slot: the C
  // backend names it `nullptr` before anything else. A Var whose sym is
  // None can be typed by the union it reaches ({None, int}, issues/048), and
  // loading it from its zero-initialised global read the int 0.
  if (v->sym == sym_nil) {
    llvm::Type *t = llvm::PointerType::getUnqual(*TheContext);
    return llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(t));
  }
  // Phi-target Var: load from its alloca slot every time
  // (each read sees the current store, which lets loops
  // re-read updated state).
  if (llvm::AllocaInst *slot = ctx.alloca_map.get(v)) {
    cchar *name = cg_get_string(v);
    llvm::Value *ld = Builder->CreateLoad(slot->getAllocatedType(), slot, name ? name : "");
    // issues/048: a narrowed copy typed S sharing a `{None, S}` slot.
    if (is_nil_scalar_llvm_type(ld->getType()) && v->type && !cg_nil_scalar(v))
      if (llvm::Value *a = nil_scalar_adapt(ld, sym_to_llvm_type(v->type))) return a;
    // ifa/218: a `{None, S}` member of a `{None, U}` slot widened for a
    // wider U reads its own representation back.
    if (is_nil_scalar_llvm_type(ld->getType()) && v->type && cg_nil_scalar(v))
      if (llvm::Value *a = nil_scalar_adapt(ld, sym_to_llvm_type(v->type))) return a;
    // ifa/218: a member narrower than its class's numeric slot reads its own
    // type back, converting as C's assignment to it would.
    llvm::Type *have = ld->getType();
    if (v->type && (have->isIntegerTy() || have->isFloatingPointTy()))
      if (llvm::Type *want = sym_to_llvm_type(v->type))
        if (want != have && (want->isIntegerTy() || want->isFloatingPointTy())) {
          if (want->isIntegerTy(1))
            return have->isIntegerTy() ? Builder->CreateICmpNE(ld, llvm::ConstantInt::get(have, 0))
                                       : Builder->CreateFCmpUNE(ld, llvm::ConstantFP::get(have, 0.0));
          return slot_store_cast(ld, want);
        }
    return ld;
  }
  // Global Var: ALWAYS load from the module-level
  // GlobalVariable.  Checking var_map first would return a
  // stale cached SSA value from a different block, causing
  // dominance violations.  Globals are unique values whose
  // current contents live in memory.
  if (llvm::GlobalVariable *gv = g_var_to_global.get(v)) {
    llvm::Type *t = sym_to_llvm_type(v->type);
    if (!t) t = llvm::PointerType::getUnqual(*TheContext);
    cchar *name = cg_get_string(v);
    llvm::Value *loaded = Builder->CreateLoad(
        t, gv, name ? name : "g");
    return loaded;
  }
  if (llvm::Value *cached = ctx.var_map.get(v)) return cached;
  // ifa/210: a function used as a VALUE (the Var is the function's own Sym)
  // is its address, or its per-Sym token with no emitted body -- the one
  // rule emit_move and value-identity dispatch already use, here for every
  // reader: an element, a field, a dict value, an argument, a return.
  // A Var TYPED by one function holds that function (a function is its own
  // singleton type), and such a formal is left out of every signature, so
  // its value is the same address: dict.__setitem__'s `v` in `d[k] = f`.
  if (Sym *fs = fun_sym_for_var(v))
    if (fs->fun) {
      if (llvm::Value *c = external_call_args ? fun_clone_called_in(ctx.fn, fs) : nullptr) return c;
      return fun_identity_token(fs);
    }
  if ((v->type && v->type == sym_nil_type) || (v->sym && (v->sym == sym_nil || v->sym == sym_nil_type))) {
    llvm::Type *t = sym_to_llvm_type(v->type);
    if (!t || !t->isPointerTy()) t = llvm::PointerType::getUnqual(*TheContext);
    return llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(t));
  }
  // Constant Sym: materialize the LLVM constant directly.
  Sym *s = get_constant(v);
  if (!s) s = v->sym;
  if (s && s->is_constant && v->type) {
    llvm::Type *t = sym_to_llvm_type(v->type);
    if (!t) return nullptr;
    llvm::Value *cv = nullptr;
    switch (s->imm.const_kind) {
      case IF1_NUM_KIND_INT:
      case IF1_NUM_KIND_UINT:
        // ifa/issues/084: this case now also covers what used to be a
        // separate name-matched special case for just sym_true/
        // sym_false ("True"/"true"/"False"/"false") -- their
        // imm.const_kind/v_int64 are already correctly populated
        // (confirmed empirically: always IF1_NUM_KIND_INT, v_int64
        // 0 or 1, across the full test suite) by the same
        // if1_const/if1_set_primitive_types machinery every other
        // int-kind constant goes through, so singling bool out by
        // name was redundant for the isIntegerTy() case and,
        // wherever a bool constant needs to become a pointer- or
        // float-typed value (e.g. boxed into an `any` slot, or
        // widened into a float-typed slot via issue 081/082's bool
        // numeric-lattice membership), any other int-kind constant
        // needs the identical treatment -- not just bool.
        if (t->isIntegerTy())
          cv = llvm::ConstantInt::get(t, (uint64_t)s->imm.v_int64,
                                      s->imm.const_kind == IF1_NUM_KIND_INT);
        else if (t->isPointerTy())
          cv = llvm::ConstantExpr::getIntToPtr(
              llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), (uint64_t)s->imm.v_int64), t);
        else if (t->isFloatingPointTy())
          cv = llvm::ConstantFP::get(t, s->imm.const_kind == IF1_NUM_KIND_INT ? (double)s->imm.v_int64
                                                                              : (double)s->imm.v_uint64);
        break;
      case IF1_NUM_KIND_FLOAT:
        if (t->isFloatingPointTy())
          cv = llvm::ConstantFP::get(t, s->imm.v_float64);
        break;
      case IF1_CONST_KIND_STRING:
        // String literal → pyc-layout global; GEP to first char.
        // Length prefix is at offset -8 from that pointer so
        // runtime helpers (_CG_string_len etc.) can read it.
        cv = materialize_pyc_string(s->imm.v_string, s->imm.v_len);
        break;
      case IF1_CONST_KIND_BYTES:
        // bytes shares str's exact buffer layout (sym_bytes
        // registration, ifa/if1/ast.cc) -- same materialization.
        cv = materialize_pyc_string(s->imm.v_string, s->imm.v_len);
        break;
      case IF1_CONST_KIND_SYMBOL:
        // Symbol constants — landed in the materialized side
        // via test against sym_to_value cache; for now opaque
        // null, downstream code that needs the symbol's
        // pointer-tagged value will run wrong on these but
        // not crash the emit.
        if (t->isPointerTy())
          cv = llvm::ConstantPointerNull::get(
              llvm::cast<llvm::PointerType>(t));
        break;
      default:
        break;
    }
    if (!cv && t->isPointerTy()) {
      cv = llvm::ConstantPointerNull::get(
          llvm::cast<llvm::PointerType>(t));
    }
    if (cv) ctx.var_map.put(v, cv);
    return cv;
  }
  return nullptr;
}

void put_result(EmitCtx &ctx, Var *v, llvm::Value *value) {
  if (!v || !value) return;
  // issues/048: an SSA binding that crosses the `{None, S}` representation
  // converts, as the C backend's assignment does through _CG_opt.
  if (v->type && (cg_nil_scalar(v) || is_nil_scalar_llvm_type(value->getType())))
    if (llvm::Value *a = nil_scalar_adapt(value, sym_to_llvm_type(v->type))) value = a;
  if (v == ctx.watch_result) ctx.watch_result_put = true;
  llvm::AllocaInst *slot = ctx.alloca_map.get(v);
  if (slot) {
    Builder->CreateStore(slot_store_cast(value, slot->getAllocatedType()), slot);
    return;
  }
  // Global Var: always also emit a real store so reads via
  // value_for_var (which loads from the GlobalVariable) see
  // the current value, not the initial null.
  if (llvm::GlobalVariable *gv = g_var_to_global.get(v)) {
    Builder->CreateStore(slot_store_cast(value, sym_to_llvm_type(v->type)), gv);
    return;  // value_for_var always loads globals fresh; var_map bind would be dead
  }
  ctx.var_map.put(v, value);
  if (value->getType()->isPointerTy() == false &&
      value->getType()->isVoidTy() == false) {
    cchar *vname = cg_get_string(v);
    if (vname && !value->hasName()) value->setName(vname);
  }
}

// -------------------------------------------------------------
// Get-or-create an extern declaration for a pyc runtime helper.
// `_CG_<name>` style — used by per-prim emitters that route to
// runtime calls (mirrors cg.cc's `_CG_%s` fprintf pattern).
// -------------------------------------------------------------

llvm::Function *get_runtime_helper(cchar *name, llvm::Type *ret_ty,
                                     llvm::ArrayRef<llvm::Type *> param_tys,
                                     bool is_va = false) {
  if (llvm::Function *existing = TheModule->getFunction(name)) return existing;
  llvm::FunctionType *ft = llvm::FunctionType::get(ret_ty, param_tys, is_va);
  return llvm::Function::Create(ft, llvm::Function::ExternalLinkage,
                                 name, TheModule.get());
}

// ifa/issues/181: a Var whose value is a function -- the function Sym
// itself, or a Var typed by one (a function is its own singleton type in
// IFA, so the type names the value). Null if it is not one.
static Sym *fun_sym_for_var(Var *v) {
  if (!v) return nullptr;
  if (v->sym && v->sym->is_fun) return v->sym;
  if (v->type && v->type->is_fun) return v->type;
  return nullptr;
}

// A symbol as a value: its number, as the C backend's _CG_Symbol.
static llvm::Value *symbol_token(Sym *s) {
  if (!s || !s->is_symbol) return nullptr;
  return llvm::ConstantExpr::getIntToPtr(llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), (uint64_t)s->id),
                                         llvm::PointerType::getUnqual(*TheContext));
}

// The identity of a function value, for id()/hash(). It must be the SAME
// value a function value carries everywhere else -- the function's address,
// which emit_move stores and value-identity dispatch compares against -- or
// `h = g; hash(h) == hash(g)` comes out False. Only a function that has no
// emitted body (used purely as a value, e.g. `hash(f)` with f never called)
// has no address; it gets a private one-byte global per Sym instead, which
// is unique and stable, and the C backend does the same (_CG_fnid).
static llvm::Value *fun_identity_token(Sym *f) {
  if (f->fun && f->fun->cg_string)
    if (llvm::Function *fn = TheModule->getFunction(f->fun->cg_string)) return fn;
  char name[64];
  snprintf(name, sizeof(name), "_CG_fnid_%d", f->id);
  if (llvm::GlobalVariable *gv = TheModule->getGlobalVariable(name, true)) return gv;
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  return new llvm::GlobalVariable(*TheModule, i8, true, llvm::GlobalValue::PrivateLinkage,
                                  llvm::ConstantInt::get(i8, 0), name);
}

// The allocator generated code calls (ifa.h, ifa_cg_set_allocator): GC_malloc
// unless the front end names its own, called with the object's kind when
// tagged. It must zero, as GC_malloc does: code generation relies on it.
std::string cg_alloc_name = "GC_malloc";
bool cg_alloc_tagged = false;
static llvm::Value *cg_alloc(llvm::Value *sz, IFAAllocKind kind, const llvm::Twine &name) {
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr = llvm::PointerType::getUnqual(*TheContext);
  if (!cg_alloc_tagged)
    return Builder->CreateCall(get_runtime_helper(cg_alloc_name.c_str(), ptr, { i64 }), { sz }, name);
  llvm::Function *f = get_runtime_helper(cg_alloc_name.c_str(), ptr, { i64, i64 });
  return Builder->CreateCall(f, { sz, llvm::ConstantInt::get(i64, kind) }, name);
}

// Get-or-create the two per-function coroutine exit blocks shared by
// every suspend point in the function (the initial suspend right
// after coro.begin, plus every mid-body await/yield/wait_read/
// wait_write), AND by the function's own normal-completion epilogue
// (P_prim_reply, emit_block_terminator) -- one shared landing pad
// for "this invocation of the coroutine function/.resume()/.destroy()
// is over" in every sense: genuinely suspended, explicitly destroyed,
// or run to completion. It does NOT distinguish those cases (no
// coro.free/GC_free call) -- pyc's GC (Boehm) reclaims the coroutine
// frame and gen_state struct once nothing references them, matching
// this codebase's memory model everywhere else (pyc_c_runtime.h's
// `_CG_Memory_Free` is a no-op by design).
//
// issues/014 empirical finding: giving "genuinely suspended" (a
// coro.suspend switch's default arm) and "explicitly destroyed"
// (i8 1) SEPARATE landing blocks -- each computing/returning a value
// via `ret <value>` -- makes LLVM's CoroSplit (confirmed on LLVM
// 18/20/22 alike, reproduced down to a ~30-line hand-written repro
// independent of pyc) silently mark that block `unreachable` in the
// .resume()/.destroy() clones instead of correctly emitting a plain
// void return there, which then cascades (via later dead-code elimination
// treating the "genuinely suspended" branch as unreachable) into
// skipping the coroutine's actual body between suspends entirely --
// observed as a generator whose yields never store their value and
// whose second-and-later `.__next__()` calls silently return nothing
// (`__pyc_more__` false, `.resume()` running straight through
// coro_start's own logic and into the completion path on the FIRST
// resume). Real clang++-compiled C++20 coroutines never hit this: a
// close read of clang's own coroutine lowering (`-Xclang
// -disable-llvm-passes` dump) shows every suspend's "genuinely
// suspended" and "destroy" arms funnel into ONE shared block that
// calls coro.end unconditionally and returns -- exactly the shape
// restored here. (`llvm.coro.free`-based freeing was ALSO part of
// the original broken design; independently, giving genuinely-
// suspended and destroy their own coro.free-based split caused the
// *ramp* itself to mis-evaluate which case it was in and free the
// frame immediately on construction -- dropped both problems at once
// by relying on GC instead.)
//
// issues/014: a generator function's declared return type is int64
// (build_fun_signature), not a pointer -- so wherever async returns
// the raw coro.begin handle directly, a generator must instead return
// its gen_state struct's address (ptrtoint'd to i64). That struct,
// not the bare LLVM coroutine handle, is what __pyc_generator__.handle
// holds and what _CG_generator_advance/_send/_value operate on.
static llvm::Value *coro_return_value(EmitCtx &ctx) {
  if (ctx.fn && ctx.fn->sym && ctx.fn->sym->is_generator && ctx.gen_state) {
    return Builder->CreatePtrToInt(ctx.gen_state, ctx.llvm_fn->getReturnType());
  }
  // issues/022: an is_async Fun's declared return type is already a
  // bare `ptr` (build_fun_signature), matching async_state's own
  // type directly -- no ptrtoint needed, unlike is_generator's int64
  // return type above. Every caller of an is_async Fun (a plain
  // call, e.g. `step(n)`) receives this pointer smuggled through
  // whatever int64 type FA inferred for the call's result (the same
  // implicit ptr<->int conversion put_result already does for any
  // mismatched-type store) -- see P_prim_await, which reverses it.
  if (ctx.fn && ctx.fn->sym && ctx.fn->sym->is_async && ctx.async_state) {
    return ctx.async_state;
  }
  return ctx.coro_hdl;
}

void ensure_coro_suspend_destroy_bbs(EmitCtx &ctx) {
  if (ctx.coro_suspend_bb) {
    ctx.coro_destroy_bb = ctx.coro_suspend_bb;
    return;
  }
  llvm::BasicBlock *old = Builder->GetInsertBlock();

  ctx.coro_suspend_bb =
      llvm::BasicBlock::Create(*TheContext, "coro_cleanup", ctx.llvm_fn);
  ctx.coro_destroy_bb = ctx.coro_suspend_bb;
  Builder->SetInsertPoint(ctx.coro_suspend_bb);
  llvm::Function *coro_end_fn = get_intrinsic_decl(llvm::Intrinsic::coro_end);
  Builder->CreateCall(coro_end_fn,
                       {ctx.coro_hdl, Builder->getFalse(),
                        llvm::ConstantTokenNone::get(*TheContext)});
  Builder->CreateRet(coro_return_value(ctx));

  if (old) Builder->SetInsertPoint(old);
}

// -------------------------------------------------------------
// issues/219 (defined below, with the checked subscript's guard).
static llvm::Value *llvm_unset_word(llvm::StructType *st, Sym *s, llvm::Value *obj, int i);
static void emit_unset_guard(EmitCtx &ctx, PNode *pn, llvm::Value *obj, cchar *field);

// P_prim_period: struct field getter and closure construction.
//
// Two sub-shapes:
//   1. Closure: lvals[0]->type is Type_FUN and pn->creates is
//      non-empty — GC_malloc a closure struct, store selector
//      at field 0 (e0) and bound-self at field 1 (e1).
//   2. Struct getter: resolve the obj's concrete type through
//      resolve_union_receiver, find the field index by symbol
//      name in obj->has, emit GEP + Load.
// -------------------------------------------------------------

bool emit_send_period(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  if (pn->prim->index != P_prim_period) return false;
  if (pn->lvals.n < 1 || pn->rvals.n < 4) return false;

  // Resolve the field-selector symbol from rvals[3].
  cchar *symbol = nullptr;
  Vec<Sym *> symbols;
  symbol_info(pn->rvals.v[3], symbols);
  if (symbols.n == 1) symbol = symbols.v[0]->name;
  else if (pn->rvals.v[3]->sym && pn->rvals.v[3]->sym->is_symbol)
    symbol = pn->rvals.v[3]->sym->name;
  if (!symbol) return false;

  Var *dst_var = pn->lvals.v[0];
  if (!dst_var || !dst_var->type) return false;

  // Closure construction case.
  if (dst_var->type->type_kind == Type_FUN && pn->creates &&
      pn->creates->n > 0 && dst_var->type->has.n >= 2) {
    llvm::StructType *closure_struct = sym_to_llvm_struct(dst_var->type);
    if (!closure_struct || closure_struct->getNumElements() < 2) {
      return false;
    }
    if (!closure_struct->isSized()) return false;
    const llvm::DataLayout &DL = TheModule->getDataLayout();
    uint64_t sz = DL.getTypeAllocSize(closure_struct);
    llvm::Value *sz_v =
        llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), sz);
    llvm::Value *dst = cg_alloc(sz_v, IFA_ALLOC_CLOSURE,
        cg_get_string(dst_var) ? cg_get_string(dst_var) : "closure");
    put_result(ctx, dst_var, dst);

    // e0 = selector (rvals[3]).
    llvm::Value *sel = symbol_token(symbols.n == 1 ? symbols.v[0] : pn->rvals.v[3]->sym);
    if (sel) {
      llvm::Value *e0 = Builder->CreateStructGEP(closure_struct, dst, 0);
      // Coerce selector to e0's field type (opaque-ptr-aware).
      llvm::Type *e0_ty = closure_struct->getElementType(0);
      if (sel->getType() != e0_ty) {
        if (sel->getType()->isPointerTy() && e0_ty->isPointerTy()) {
          // opaque ptrs, no cast.
        } else if (sel->getType()->isIntegerTy() && e0_ty->isPointerTy()) {
          sel = Builder->CreateIntToPtr(sel, e0_ty);
        } else if (sel->getType()->isPointerTy() && e0_ty->isIntegerTy()) {
          sel = Builder->CreatePtrToInt(sel, e0_ty);
        }
      }
      Builder->CreateStore(sel, e0);
    }
    // e1 = bound self (rvals[1]).
    llvm::Value *bound = value_for_var(ctx, pn->rvals.v[1]);
    if (bound) {
      llvm::Value *e1 = Builder->CreateStructGEP(closure_struct, dst, 1);
      llvm::Type *e1_ty = closure_struct->getElementType(1);
      if (bound->getType() != e1_ty) {
        if (bound->getType()->isPointerTy() && e1_ty->isPointerTy()) {
          // opaque ptrs.
        }
      }
      Builder->CreateStore(bound, e1);
    }
    return true;
  }

  {  // issues/258: one of several classes; each arm reads that class's prototype
    Vec<Sym *> classes;
    Vec<Var *> protos;
    Vec<int> slots;
    std::string why;
    if (cg_class_read_arms(pn->rvals.v[1]->type, symbol, classes, protos, slots, why)) {
      if (!dst_var->live) return true;
      if (why.size())
        codegen_fail(pn, "the attribute '%s' cannot be read through a class known only at run time: %s (issues/258)",
                     symbol, why.c_str());
      llvm::Value *cv = value_for_var(ctx, pn->rvals.v[1]);
      llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
      if (!cv || !dst_ty || dst_ty->isVoidTy()) return false;
      llvm::Value *res = nullptr;
      for (int k = classes.n - 1; k >= 0; k--) {
        Sym *pt = protos[k]->type;
        if (!cg_field_live(pt, slots[k]) || !llvm_member_exists(pt, slots[k]))
          codegen_fail(pn, "the class attribute '%s' of '%s' has no value to read (issues/258)", symbol,
                       classes[k]->name);
        cg_note_slot_use(pt, slots[k], 1);
        llvm::StructType *st = sym_to_llvm_struct(pt);
        int si = llvm_fld(pt, slots[k]);
        llvm::Value *proto = value_for_var(ctx, protos[k]);
        if (!st || !proto || si >= (int)st->getNumElements()) return false;
        llvm::Value *v = Builder->CreateLoad(st->getElementType(si), Builder->CreateStructGEP(st, proto, si), "cread");
        if (v->getType() != dst_ty) {
          if (v->getType()->isIntegerTy() && dst_ty->isIntegerTy())
            v = int_width_cast(v, dst_ty);
          else if (v->getType()->isPointerTy() && dst_ty->isIntegerTy())
            v = Builder->CreatePtrToInt(v, dst_ty);
          else if (v->getType()->isIntegerTy() && dst_ty->isPointerTy())
            v = Builder->CreateIntToPtr(v, dst_ty);
          else
            codegen_fail(pn, "the class attribute '%s' has one representation in one class and another in another, "
                             "which is not supported (issues/258)", symbol);
        }
        res = res ? Builder->CreateSelect(Builder->CreateICmpEQ(cv, get_class_object_global(classes[k]), "iscls"), v, res)
                  : v;
      }
      put_result(ctx, dst_var, res);
      return true;
    }
  }

  // ifa/206 step 2: the union's members disagree about this field's layout
  // or representation, so no one member's layout reads it. Each arm reads
  // through the object's own layout, chosen by its tag (mirrors cg.cc).
  {
    Vec<Sym *> arms;
    Vec<int> arm_slots;
    if (cg_union_read_arms(ctx.fn, pn->rvals.v[1]->type, symbol, arms, arm_slots)) {
      llvm::Value *obj = value_for_var(ctx, pn->rvals.v[1]);
      llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
      if (!obj || !dst_ty || dst_ty->isVoidTy()) return false;
      emit_unset_guard(ctx, pn, obj, symbol);  // issues/219
      llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
      llvm::Function *cur_fn = Builder->GetInsertBlock()->getParent();
      llvm::BasicBlock *merge_bb = llvm::BasicBlock::Create(*TheContext, "uread.merge", cur_fn);
      llvm::Value *tag = Builder->CreateLoad(ptr_ty, obj, "classtag");
      std::vector<std::pair<llvm::Value *, llvm::BasicBlock *>> incoming;
      for (int k = 0; k < arms.n; k++) {
        llvm::BasicBlock *next_bb = nullptr;
        if (k < arms.n - 1) {
          llvm::BasicBlock *hit_bb = llvm::BasicBlock::Create(*TheContext, "uread.hit", cur_fn);
          next_bb = llvm::BasicBlock::Create(*TheContext, "uread.next", cur_fn);
          Builder->CreateCondBr(Builder->CreateICmpEQ(tag, get_classtag_global(arms[k]), "tagcmp"), hit_bb, next_bb);
          Builder->SetInsertPoint(hit_bb);
        }
        llvm::StructType *st = sym_to_llvm_struct(arms[k]);
        int si = llvm_fld(arms[k], arm_slots[k]);
        if (!st || si >= (int)st->getNumElements()) return false;
        llvm::Type *fty = st->getElementType(si);
        llvm::Value *v = Builder->CreateLoad(fty, Builder->CreateStructGEP(st, obj, si), "uread");
        if (v->getType() != dst_ty) {
          // issues/196: a clone whose field is only None (a pointer) or a
          // {None, S} beside one holding {None, S} (SyntaxError's lineno).
          if (llvm::Value *a = nil_scalar_adapt(v, dst_ty))
            v = a;
          else if (v->getType()->isIntegerTy() && dst_ty->isFloatingPointTy())
            v = Builder->CreateSIToFP(v, dst_ty);
          else if (v->getType()->isFloatingPointTy() && dst_ty->isFloatingPointTy())
            v = Builder->CreateFPCast(v, dst_ty);
          else if (v->getType()->isIntegerTy() && dst_ty->isIntegerTy())
            v = int_width_cast(v, dst_ty);
          else if (v->getType()->isPointerTy() && dst_ty->isIntegerTy())
            v = Builder->CreatePtrToInt(v, dst_ty);
          else if (v->getType()->isIntegerTy() && dst_ty->isPointerTy())
            v = Builder->CreateIntToPtr(v, dst_ty);
          else if (!(v->getType()->isPointerTy() && dst_ty->isPointerTy())) {
            fail("field type mismatch reading a union receiver's '%s' field (ifa/206)", symbol);
            return false;
          }
        }
        incoming.push_back({v, Builder->GetInsertBlock()});
        Builder->CreateBr(merge_bb);
        if (next_bb) Builder->SetInsertPoint(next_bb);
      }
      Builder->SetInsertPoint(merge_bb);
      llvm::PHINode *phi = Builder->CreatePHI(dst_ty, (unsigned)incoming.size(),
                                              cg_get_string(dst_var) ? cg_get_string(dst_var) : "uread");
      for (auto &in : incoming) phi->addIncoming(in.first, in.second);
      put_result(ctx, dst_var, phi);
      return true;
    }
  }

  // Struct getter case.  Resolve union → concrete component,
  // find field index by name, GEP + Load.
  Sym *obj_sym = pn->rvals.v[1]->type;
  Var *obj_var = pn->rvals.v[1];
  if (obj_sym && (obj_sym->is_meta_type || cg_tuple_instance_proto_var(obj_sym))) {
    // issues/184: a read through a CLASS VALUE reads the class's prototype
    // global (one class per contour; mirrors cg.cc). issues/220: and so
    // does one through a NamedTuple instance.
    Var *pv = obj_sym->is_meta_type ? cg_meta_proto_var(obj_sym) : cg_tuple_instance_proto_var(obj_sym);
    if (!pv || !pv->type) {
      if (!dst_var->live) return true;
      codegen_fail(pn, "the class attribute '%s' has no prototype to read (issues/184)", symbol);
    }
    obj_sym = pv->type;
    obj_var = pv;
  }
  obj_sym = resolve_union_receiver(obj_sym, symbol);
  if (!obj_sym) {
    return false;
  }
  int field_idx = -1;
  for (int i = 0; i < obj_sym->has.n; i++) {
    if (obj_sym->has.v[i] && symbol == obj_sym->has.v[i]->name) {
      field_idx = i;
      break;
    }
  }
  if (field_idx < 0) {
    return false;
  }
  // ifa/200 A1: the same blind-cast obligation the C backend records at
  // its field read (cg.cc), checked by cg_check_layout_contract at the end
  // of cg_emit_llvm.
  cg_note_field_access(ctx.fn, obj_var, obj_sym, field_idx);
  // ifa/201: a member that does not exist has nothing to load. A read kept
  // live only for its None check has a dead result (the check is already
  // emitted); any other read of it is refused, as the C backend refuses it.
  if (!llvm_member_exists(obj_sym, field_idx)) {
    if (!dst_var->live) return true;
    codegen_fail(pn, "the attribute '%s' is not a field of the receiver's type '%s' (ifa/102)", symbol,
                 obj_sym->name ? obj_sym->name : "?");
  }

  llvm::StructType *obj_struct = sym_to_llvm_struct(obj_sym);
  int slot_idx = llvm_fld(obj_sym, field_idx);
  if (!obj_struct || slot_idx >= (int)obj_struct->getNumElements()) {
    return false;
  }
  llvm::Value *obj = value_for_var(ctx, obj_var);
  if (!obj) {
    return false;
  }
  emit_unset_guard(ctx, pn, obj, symbol);  // issues/219
  llvm::Value *gep =
      Builder->CreateStructGEP(obj_struct, obj, slot_idx);
  llvm::Type *field_ty = obj_struct->getElementType(slot_idx);
  llvm::Value *loaded = Builder->CreateLoad(
      field_ty, gep,
      cg_get_string(dst_var) ? cg_get_string(dst_var) : "");
  // Coerce to dst's expected type if it differs (e.g. dst is
  // a wider integer-typed local).
  llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
  if (dst_ty && loaded->getType() != dst_ty) {
    if (loaded->getType()->isPointerTy() && dst_ty->isPointerTy()) {
      // opaque ptrs.
    } else if (loaded->getType()->isIntegerTy() && dst_ty->isIntegerTy()) {
      loaded = int_width_cast(loaded, dst_ty);
    } else if (loaded->getType()->isPointerTy() && dst_ty->isIntegerTy()) {
      loaded = Builder->CreatePtrToInt(loaded, dst_ty);
    } else if (loaded->getType()->isIntegerTy() && dst_ty->isPointerTy()) {
      loaded = Builder->CreateIntToPtr(loaded, dst_ty);
    }
  }
  put_result(ctx, dst_var, loaded);
  return true;
}

// -------------------------------------------------------------
// P_prim_setter: struct field setter.
// Resolves symbol from rvals[3], looks up the field index in the
// union-resolved obj type, emits GEP + Store.  Optionally also
// stores into lvals[0] for chained-assignment semantics.
// -------------------------------------------------------------

bool emit_send_setter(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_setter) return false;
  if (pn->rvals.n < 5) return false;

  cchar *symbol = nullptr;
  if (pn->rvals.v[3] && pn->rvals.v[3]->sym &&
      pn->rvals.v[3]->sym->is_symbol)
    symbol = pn->rvals.v[3]->sym->name;
  if (!symbol) {
    Vec<Sym *> symbols;
    symbol_info(pn->rvals.v[3], symbols);
    if (symbols.n == 1) symbol = symbols.v[0]->name;
  }
  if (!symbol) return false;

  Sym *obj_sym = pn->rvals.v[1]->type;
  obj_sym = resolve_union_store(obj_sym, symbol);
  if (!obj_sym) return false;

  int field_idx = -1;
  for (int i = 0; i < obj_sym->has.n; i++) {
    if (obj_sym->has.v[i] && symbol == obj_sym->has.v[i]->name) {
      field_idx = i;
      break;
    }
  }
  if (field_idx < 0) return false;

  // Dead-field elision: skip the store when the receiver or field is non-live
  // or constant-folded (matching cg.cc:812 `cg_field_live`).
  bool obj_live = pn->rvals.v[1] && pn->rvals.v[1]->live;
  bool field_live = obj_live && cg_field_live(obj_sym, field_idx);
  bool res_live = pn->lvals.n > 0 && pn->lvals.v[0] && pn->lvals.v[0]->live;
  // issues/219: the set bit is written even when the value is not (a
  // constant, a field nothing reads): a checked read still tests it.
  // A receiver of several classes is stamped per class, by its tag, at that
  // class's own bit (as cg.cc's setter; the read tests it the same way).
  Vec<Sym *> set_cls;
  Vec<int> set_idx;
  bool set_by_tag = false;
  if (obj_live && pn->rvals.v[1]->type != obj_sym) {
    Vec<Sym *> cls;
    Vec<int> idx;
    cg_unset_arms(pn, symbol, cls, idx, &set_by_tag);
    for (int k = 0; k < cls.n; k++)
      if (cg_unset_repr(cls[k], idx[k]) == CG_UNSET_BIT || cg_layout_words_first(cls[k]))
        set_cls.add(cls[k]), set_idx.add(idx[k]);
  } else if (obj_live && (cg_unset_repr(obj_sym, field_idx) == CG_UNSET_BIT || cg_layout_words_first(obj_sym)))
    set_cls.add(obj_sym), set_idx.add(field_idx);
  bool set_bit = set_cls.n > 0;
  if (!field_live && !res_live && !set_bit) return true;

  // pyc issues/closed/244: a store per class where one layout cannot serve
  // them all (mirrors cg.cc).
  Vec<Sym *> arms;
  Vec<int> arm_slots;
  bool by_class = field_live && cg_union_store_arms(ctx.fn, pn->rvals.v[1]->type, symbol, arms, arm_slots);
  if (field_live && !by_class)  // as cg.cc: a field nothing stores through needs no agreement
    cg_note_field_access(ctx.fn, pn->rvals.v[1], obj_sym, field_idx);  // ifa/200 A1, as at the read

  llvm::StructType *obj_struct = sym_to_llvm_struct(obj_sym);
  int slot_idx = llvm_fld(obj_sym, field_idx);
  if (field_live && (!obj_struct || slot_idx >= (int)obj_struct->getNumElements()))
    return false;

  for (Sym *c : set_cls) {
    llvm::StructType *cst = sym_to_llvm_struct(c);
    if (!cst || llvm_fld(c, c->has.n) >= (int)cst->getNumElements()) return false;
  }
  llvm::Value *obj = field_live || set_bit ? value_for_var(ctx, pn->rvals.v[1]) : nullptr;
  llvm::Value *val = value_for_var(ctx, pn->rvals.v[4]);
  if ((field_live || set_bit) && !obj) return false;
  if (!val && (field_live || res_live)) return false;

  auto store_field = [&](llvm::StructType *st, int si) {
    llvm::Value *v = val;
    llvm::Value *gep = Builder->CreateStructGEP(st, obj, si);
    llvm::Type *field_ty = st->getElementType(si);
    if (llvm::Value *a = nil_scalar_adapt(v, field_ty)) v = a;  // issues/048
    if (v->getType() != field_ty) {
      if (v->getType()->isIntegerTy() && field_ty->isPointerTy()) {
        v = Builder->CreateIntToPtr(v, field_ty);
      } else if (v->getType()->isPointerTy() && field_ty->isIntegerTy()) {
        v = Builder->CreatePtrToInt(v, field_ty);
      } else if (v->getType()->isIntegerTy() && field_ty->isIntegerTy()) {
        v = int_width_cast(v, field_ty);
      }
    }
    Builder->CreateStore(v, gep);
  };
  if (by_class) {
    llvm::Function *fn = Builder->GetInsertBlock()->getParent();
    llvm::Value *tag = Builder->CreateLoad(llvm::PointerType::getUnqual(*TheContext), obj, "classtag");
    for (int k = 0; k < arms.n; k++) {
      llvm::StructType *st = sym_to_llvm_struct(arms[k]);
      int si = llvm_fld(arms[k], arm_slots[k]);
      if (!st || si >= (int)st->getNumElements()) return false;
      llvm::BasicBlock *hit = llvm::BasicBlock::Create(*TheContext, "ustore.hit", fn);
      llvm::BasicBlock *next = llvm::BasicBlock::Create(*TheContext, "ustore.next", fn);
      Builder->CreateCondBr(Builder->CreateICmpEQ(tag, get_classtag_global(arms[k]), "tagcmp"), hit, next);
      Builder->SetInsertPoint(hit);
      store_field(st, si);
      Builder->CreateBr(next);
      Builder->SetInsertPoint(next);
    }
  } else if (field_live)
    store_field(obj_struct, slot_idx);
  // issues/219: the field is set from now on.
  if (set_bit) {
    llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    llvm::Function *fn = Builder->GetInsertBlock()->getParent();
    llvm::Value *tag = set_by_tag ? Builder->CreateLoad(ptr_ty, obj, "classtag") : nullptr;
    for (int k = 0; k < set_cls.n; k++) {
      llvm::BasicBlock *next = nullptr;
      if (set_by_tag) {
        llvm::BasicBlock *hit = llvm::BasicBlock::Create(*TheContext, "setbit.class", fn);
        next = llvm::BasicBlock::Create(*TheContext, "setbit.next", fn);
        Builder->CreateCondBr(Builder->CreateICmpEQ(tag, get_classtag_global(set_cls[k]), "tagcmp"), hit, next);
        Builder->SetInsertPoint(hit);
      }
      llvm::Value *wp = llvm_unset_word(sym_to_llvm_struct(set_cls[k]), set_cls[k], obj, set_idx[k]);
      llvm::Value *w = Builder->CreateLoad(i64, wp, "set_word");
      Builder->CreateStore(Builder->CreateOr(w, llvm::ConstantInt::get(i64, 1ull << (cg_unset_bit(set_cls[k], set_idx[k]) % 64))), wp);
      if (next) {
        Builder->CreateBr(next);
        Builder->SetInsertPoint(next);
      }
    }
  }
  // Chained-assignment forward into lvals[0].
  if (res_live) {
    put_result(ctx, pn->lvals.v[0], val);
  }
  return true;
}

// -------------------------------------------------------------
// Arithmetic and comparison operators: direct LLVM IR ops keyed
// on prim index.  Unlike the C backend (which calls _CG_<name>
// runtime helpers), LLVM emits CreateAdd/Sub/ICmp/FCmp directly.
//
// Operand layout from IF1 prim-call convention:
//   rvals[n-3] = lhs (the __operator receiver if present)
//   rvals[n-1] = rhs
// Materialized's lower_send_binop reads at these positions
// (cg_normalize_v2.cc:662).
// -------------------------------------------------------------

// -------------------------------------------------------------
// emit_send_unaryop — P_prim_lnot and P_prim_minus.
// -------------------------------------------------------------

// `nsw` exactly where the C backend's arithmetic is signed-overflow UB:
// the result's pyc type is a signed integer and the operation is at least
// 32 bits wide (C promotes int8/int16 operands to int, so they cannot
// overflow at their own width). Unsigned types and bool wrap by definition
// and get no flag. pyc's own code that relies on wrapping goes through
// _CG_hash_mix, which wraps in unsigned arithmetic.
static bool int_op_is_nsw(Var *dst_v, llvm::Value *operand) {
  if (fint_wraps) return false;
  if (!dst_v || !dst_v->type || !operand || !operand->getType()->isIntegerTy()) return false;
  if (dst_v->type->num_kind != IF1_NUM_KIND_INT) return false;
  return operand->getType()->getIntegerBitWidth() >= 32;
}

bool emit_send_unaryop(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  int op = pn->prim->index;
  // P_prim_not is Python's bitwise `~` (int.__invert__). It was not
  // claimed here, and the fallback emitted nothing usable: every value
  // computed from `~x` was silently dropped, so SHA-1's `(~B) & D` round
  // function vanished from shedskin_examples/sha and every digest was
  // wrong on LLVM (the C backend has _CG_prim_not).
  if (!cg_unaryop_prim(op)) return false;

  // Return true (claimed) even when operands are missing — these are
  // dead/pruned nodes; falling through to emit_send_default_prim would
  // produce a spurious _CG_<name> call for an operation with no result.
  if (pn->rvals.n < 1 || pn->lvals.n < 1) return true;
  Var *src = pn->rvals.v[pn->rvals.n - 1];
  Var *dst = pn->lvals.v[0];
  if (!src || !dst) return true;

  llvm::Value *val = value_for_var(ctx, src);
  if (!val) return true;

  llvm::Value *res = nullptr;
  if (op == P_prim_lnot) {
    if (val->getType()->isIntegerTy()) {
      llvm::Value *zero = llvm::ConstantInt::get(val->getType(), 0);
      res = Builder->CreateICmpEQ(val, zero);
    } else if (val->getType()->isFloatTy() || val->getType()->isDoubleTy()) {
      llvm::Value *zero = llvm::ConstantFP::get(val->getType(), 0.0);
      res = Builder->CreateFCmpOEQ(val, zero);
    } else if (val->getType()->isPointerTy()) {
      llvm::Value *zero = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(val->getType()));
      res = Builder->CreateICmpEQ(val, zero);
    } else {
      res = Builder->CreateNot(val);
    }
  } else if (op == P_prim_not) {
    if (val->getType()->isIntegerTy()) res = Builder->CreateNot(val);
  } else if (op == P_prim_minus) {
    if (val->getType()->isFloatTy() || val->getType()->isDoubleTy()) {
      res = Builder->CreateFNeg(val);
    } else if (val->getType()->isIntegerTy()) {
      res = Builder->CreateNeg(val, "", int_op_is_nsw(dst, val));
    }
  }

  if (!res) {
    // Live unaryop with an unsupported operand type — not a dead node,
    // so silently returning true would leave dst uninitialized.
    cchar *src_ty_name = src->type ? cg_get_string(src->type) : "?";
    std::string llvm_ty;
    llvm::raw_string_ostream os(llvm_ty);
    val->getType()->print(os);
    os.flush();
    codegen_fail(pn, "emit_send_unaryop: op %d unsupported for operand type %s (LLVM value of type %s%s)",
                 op, src_ty_name ? src_ty_name : "?", llvm_ty.c_str(),
                 ctx.alloca_map.get(src) ? ", from a phi slot" : "");
  }

  // Coerce to dst's expected LLVM type
  llvm::Type *dst_ty = sym_to_llvm_type(dst->type);
  if (dst_ty && res->getType() != dst_ty) {
    if (res->getType()->isIntegerTy() && dst_ty->isIntegerTy()) {
      res = Builder->CreateZExtOrTrunc(res, dst_ty);
    } else if (res->getType()->isIntegerTy() && dst_ty->isFloatTy()) {
      res = Builder->CreateSIToFP(res, dst_ty);
    } else if (res->getType()->isFloatTy() && dst_ty->isIntegerTy()) {
      res = Builder->CreateFPToSI(res, dst_ty);
    }
  }
  put_result(ctx, dst, res);
  return true;
}

static void emit_salvage_trap(EmitCtx &ctx, cchar *kind, Var *dst_v = nullptr) {
  cg_trap_census("llvm", kind, ctx.fn);
  llvm::Function *trap_fn = get_intrinsic_decl(llvm::Intrinsic::trap);
  Builder->CreateCall(trap_fn);
  if (dst_v && dst_v->type) {
    llvm::Type *dst_ty = sym_to_llvm_type(dst_v->type);
    if (dst_ty && !dst_ty->isVoidTy()) {
      put_result(ctx, dst_v, llvm::Constant::getNullValue(dst_ty));
    }
  }
}

// Integer `/` and `%` by zero are undefined in LLVM (`sdiv x, 0` is poison:
// the program read garbage, and a branch on it crashed), as is INT_MIN / -1.
// A zero divisor stops the program with a message naming the source line
// (a private function in the module, so no runtime library must supply
// it); -1 wraps (`x / -1` is `0 - x`, `x % -1` is 0). Returns the divisor
// to divide by (never 0 or -1) and sets `*neg1` to "the divisor is -1".
static llvm::Function *get_div_zero_fn() {
  const char *name = "_CG_div_by_zero";
  if (llvm::Function *f = TheModule->getFunction(name)) return f;
  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr = llvm::PointerType::getUnqual(*TheContext);
  llvm::Type *void_ty = llvm::Type::getVoidTy(*TheContext);
  llvm::Function *f = llvm::Function::Create(llvm::FunctionType::get(void_ty, {ptr, i64}, false),
                                             llvm::Function::PrivateLinkage, name, TheModule.get());
  f->setDoesNotReturn();
  f->addFnAttr(llvm::Attribute::Cold);
  f->addFnAttr(llvm::Attribute::NoInline);
  llvm::IRBuilder<> b(llvm::BasicBlock::Create(*TheContext, "entry", f));
  llvm::Function *write_fn = get_runtime_helper("write", i64, {i32, ptr, i64});
  llvm::Function *exit_fn = get_runtime_helper("exit", void_ty, {i32});
  // The program may have declared these itself (MLite's `exit(i64)`):
  // call them as declared.
  auto call = [&](llvm::Function *fn, std::vector<llvm::Value *> args) {
    llvm::FunctionType *ft = fn->getFunctionType();
    for (size_t i = 0; i < args.size() && i < ft->getNumParams(); ++i) {
      llvm::Type *want = ft->getParamType(i);
      if (args[i]->getType() != want && args[i]->getType()->isIntegerTy() && want->isIntegerTy())
        args[i] = b.CreateSExtOrTrunc(args[i], want);
    }
    b.CreateCall(fn, args);
  };
  call(write_fn, {llvm::ConstantInt::get(i32, 2), f->getArg(0), f->getArg(1)});
  call(exit_fn, {llvm::ConstantInt::get(i32, 1)});
  b.CreateUnreachable();
  return f;
}

static llvm::Value *guard_int_divisor(PNode *pn, llvm::Value *rhs, llvm::Value **neg1) {
  llvm::Type *ty = rhs->getType();
  llvm::Value *is_zero = Builder->CreateICmpEQ(rhs, llvm::ConstantInt::get(ty, 0), "div.zero");
  llvm::Function *cur = Builder->GetInsertBlock()->getParent();
  llvm::BasicBlock *zero_bb = llvm::BasicBlock::Create(*TheContext, "div.by_zero", cur);
  llvm::BasicBlock *ok_bb = llvm::BasicBlock::Create(*TheContext, "div.ok", cur);
  Builder->CreateCondBr(is_zero, zero_bb, ok_bb,
                        llvm::MDBuilder(*TheContext).createBranchWeights(1, 1000000));
  Builder->SetInsertPoint(zero_bb);
  char msg[512];
  cchar *file = pn->code ? pn->code->pathname() : nullptr;
  if (file && llvm_codegen_display_path) file = llvm_codegen_display_path(file);
  int line = pn->code ? pn->code->line() : 0;
  if (file && *file && line > 0)
    snprintf(msg, sizeof(msg), "%s:%d: error: integer division by zero\n", file, line);
  else
    snprintf(msg, sizeof(msg), "error: integer division by zero\n");
  llvm::Value *text = Builder->CreateGlobalString(msg, "div.zero.msg");
  Builder->CreateCall(get_div_zero_fn(),
                      {text, llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), strlen(msg))});
  Builder->CreateUnreachable();
  Builder->SetInsertPoint(ok_bb);
  *neg1 = Builder->CreateICmpEQ(rhs, llvm::ConstantInt::getSigned(ty, -1), "div.neg1");
  return Builder->CreateSelect(*neg1, llvm::ConstantInt::get(ty, 1), rhs);
}

// `**`, matching pyc_c_runtime.h's _CG_prim_pow: int ** int is exact
// (_CG_int_pow), and anything else is libm's pow on doubles. There was
// no handler at all -- `**` is not in cg_binop_family, and the default
// fallback declined it on the operator-symbol operand -- so every power
// was silently emitted as nothing and read back as 0 (nbody printed
// 0.000000000 for every energy; ifa/issues/180). The pow call is
// `nobuiltin`: LLVM would otherwise fold pow(x, 2.0) to x*x, which
// differs from glibc's pow (and so from CPython) on ~0.08% of inputs.
static bool emit_send_pow(EmitCtx &ctx, PNode *pn) {
  if (pn->rvals.n < 4 || pn->lvals.n < 1) return false;
  Var *lhs_v = pn->rvals.v[pn->rvals.n - 3];
  Var *rhs_v = pn->rvals.v[pn->rvals.n - 1];
  Var *dst_v = pn->lvals.v[0];
  if (!lhs_v || !rhs_v || !dst_v) return false;
  llvm::Value *lhs = value_for_var(ctx, lhs_v);
  llvm::Value *rhs = value_for_var(ctx, rhs_v);
  if (!lhs || !rhs) return false;
  llvm::Type *i64 = Builder->getInt64Ty();
  llvm::Type *f64 = Builder->getDoubleTy();
  llvm::Value *res;
  if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
    llvm::Function *fn = get_runtime_helper("_CG_int_pow", i64, {i64, i64});
    res = Builder->CreateCall(fn, {int_width_cast(lhs, i64), int_width_cast(rhs, i64)});
  } else {
    auto to_f64 = [&](llvm::Value *v) -> llvm::Value * {
      if (v->getType()->isIntegerTy(1)) return Builder->CreateUIToFP(v, f64);
      if (v->getType()->isIntegerTy()) return Builder->CreateSIToFP(v, f64);
      if (v->getType()->isFloatingPointTy() && v->getType() != f64) return Builder->CreateFPCast(v, f64);
      return v;
    };
    lhs = to_f64(lhs);
    rhs = to_f64(rhs);
    if (!lhs->getType()->isDoubleTy() || !rhs->getType()->isDoubleTy()) return false;
    llvm::Function *fn = get_runtime_helper("pow", f64, {f64, f64});
    llvm::CallInst *call = Builder->CreateCall(fn, {lhs, rhs});
    call->addFnAttr(llvm::Attribute::NoBuiltin);
    res = call;
  }
  llvm::Type *dst_ty = sym_to_llvm_type(dst_v->type);
  if (dst_ty && dst_ty != res->getType()) {
    if (dst_ty->isIntegerTy() && res->getType()->isIntegerTy())
      res = int_width_cast(res, dst_ty);
    else if (dst_ty->isFloatingPointTy() && res->getType()->isFloatingPointTy())
      res = Builder->CreateFPCast(res, dst_ty);
    else if (dst_ty->isFloatingPointTy() && res->getType()->isIntegerTy())
      res = Builder->CreateSIToFP(res, dst_ty);
    else if (dst_ty->isIntegerTy() && res->getType()->isFloatingPointTy())
      res = Builder->CreateFPToSI(res, dst_ty);
  }
  put_result(ctx, dst_v, res);
  return true;
}

bool emit_send_binop(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  int idx = pn->prim->index;
  if (idx == P_prim_pow) return emit_send_pow(ctx, pn);
  if (!cg_binop_family(idx)) return false;
  if (pn->rvals.n < 4 || pn->lvals.n < 1) return false;
  Var *lhs_v = pn->rvals.v[pn->rvals.n - 3];
  Var *rhs_v = pn->rvals.v[pn->rvals.n - 1];
  Var *dst_v = pn->lvals.v[0];
  if (!lhs_v || !rhs_v || !dst_v) return false;
  llvm::Value *lhs = value_for_var(ctx, lhs_v);
  llvm::Value *rhs = value_for_var(ctx, rhs_v);
  if (!lhs || !rhs) return false;

  bool is_float = lhs->getType()->isFloatingPointTy() || rhs->getType()->isFloatingPointTy();
  // Coerce rhs/lhs types to match (int<->float or int<->int width match).
  if (lhs->getType() != rhs->getType()) {
    if (lhs->getType()->isFloatingPointTy() && rhs->getType()->isIntegerTy()) {
      rhs = Builder->CreateSIToFP(rhs, lhs->getType());
    } else if (lhs->getType()->isIntegerTy() && rhs->getType()->isFloatingPointTy()) {
      lhs = Builder->CreateSIToFP(lhs, rhs->getType());
    } else if (lhs->getType()->isIntegerTy() && rhs->getType()->isIntegerTy()) {
      if (lhs->getType()->getIntegerBitWidth() < rhs->getType()->getIntegerBitWidth()) {
        lhs = int_width_cast(lhs, rhs->getType());
      } else {
        rhs = int_width_cast(rhs, lhs->getType());
      }
    }
  }

  if (lhs->getType() != rhs->getType()) {
    codegen_fail(pn, "binary operand type mismatch (ifa/102)");
  }

  llvm::Value *res = nullptr;
  switch (idx) {
    case P_prim_add:
      res = is_float ? Builder->CreateFAdd(lhs, rhs)
                     : Builder->CreateAdd(lhs, rhs, "", false, int_op_is_nsw(dst_v, lhs));
      break;
    case P_prim_subtract:
      res = is_float ? Builder->CreateFSub(lhs, rhs)
                     : Builder->CreateSub(lhs, rhs, "", false, int_op_is_nsw(dst_v, lhs));
      break;
    case P_prim_mult:
      res = is_float ? Builder->CreateFMul(lhs, rhs)
                     : Builder->CreateMul(lhs, rhs, "", false, int_op_is_nsw(dst_v, lhs));
      break;
    case P_prim_div:
      if (is_float) {
        res = Builder->CreateFDiv(lhs, rhs);
      } else {
        llvm::Value *neg1 = nullptr;
        llvm::Value *d = guard_int_divisor(pn, rhs, &neg1);
        res = Builder->CreateSelect(neg1, Builder->CreateSub(llvm::ConstantInt::get(lhs->getType(), 0), lhs),
                                    Builder->CreateSDiv(lhs, d));
      }
      break;
    case P_prim_mod: {
      // Same fix as pyc_c_runtime.h's _CG_prim_mod (issues/041): LLVM's
      // frem/srem are truncated-toward-zero, like C's `%`/fmod -- the
      // wrong sign convention vs. Python's floored modulo (result
      // takes the divisor's sign, not the dividend's; confirmed
      // pre-existing and separate from any type-support gap via
      // `-7 % 3` giving -1 instead of Python's 2). Apply the standard
      // truncated-to-floored adjustment via select, no new blocks
      // needed.
      llvm::Value *rem = nullptr;
      if (is_float) {
        rem = Builder->CreateFRem(lhs, rhs);
      } else {
        llvm::Value *neg1 = nullptr;
        llvm::Value *d = guard_int_divisor(pn, rhs, &neg1);
        rem = Builder->CreateSelect(neg1, llvm::ConstantInt::get(lhs->getType(), 0),
                                    Builder->CreateSRem(lhs, d));
      }
      llvm::Value *zero = is_float ? (llvm::Value *)llvm::ConstantFP::get(lhs->getType(), 0.0)
                                    : (llvm::Value *)llvm::ConstantInt::get(lhs->getType(), 0);
      llvm::Value *rem_nonzero = is_float ? Builder->CreateFCmpUNE(rem, zero)  // C's !=
                                           : Builder->CreateICmpNE(rem, zero);
      llvm::Value *rem_neg = is_float ? Builder->CreateFCmpOLT(rem, zero)
                                       : Builder->CreateICmpSLT(rem, zero);
      llvm::Value *rhs_neg = is_float ? Builder->CreateFCmpOLT(rhs, zero)
                                       : Builder->CreateICmpSLT(rhs, zero);
      llvm::Value *need_adjust = Builder->CreateAnd(rem_nonzero, Builder->CreateXor(rem_neg, rhs_neg));
      llvm::Value *adjusted = is_float ? Builder->CreateFAdd(rem, rhs) : Builder->CreateAdd(rem, rhs);
      res = Builder->CreateSelect(need_adjust, adjusted, rem);
      break;
    }
    case P_prim_lsh:  res = Builder->CreateShl(lhs, rhs);  break;
    case P_prim_rsh:  res = Builder->CreateAShr(lhs, rhs); break;
    case P_prim_and:  res = Builder->CreateAnd(lhs, rhs);  break;
    case P_prim_or:   res = Builder->CreateOr(lhs, rhs);   break;
    case P_prim_xor:  res = Builder->CreateXor(lhs, rhs);  break;
    // Comparison family.
    case P_prim_less:
      res = is_float ? Builder->CreateFCmpOLT(lhs, rhs)
                     : Builder->CreateICmpSLT(lhs, rhs);
      break;
    case P_prim_lessorequal:
      res = is_float ? Builder->CreateFCmpOLE(lhs, rhs)
                     : Builder->CreateICmpSLE(lhs, rhs);
      break;
    case P_prim_greater:
      res = is_float ? Builder->CreateFCmpOGT(lhs, rhs)
                     : Builder->CreateICmpSGT(lhs, rhs);
      break;
    case P_prim_greaterorequal:
      res = is_float ? Builder->CreateFCmpOGE(lhs, rhs)
                     : Builder->CreateICmpSGE(lhs, rhs);
      break;
    case P_prim_equal:
      res = is_float ? Builder->CreateFCmpOEQ(lhs, rhs)
                     : Builder->CreateICmpEQ(lhs, rhs);
      break;
    case P_prim_notequal:
      // UNORDERED not-equal, as C's != and Python's: true when either side
      // is a NaN, so `x != x` is the NaN test (math.isnan, issues/207).
      // ONE (ordered) made it false for a NaN, unlike the C backend.
      res = is_float ? Builder->CreateFCmpUNE(lhs, rhs)
                     : Builder->CreateICmpNE(lhs, rhs);
      break;
    default:
      return false;
  }
  if (!res) return false;

  // Coerce to dst's expected LLVM type (widen booleans
  // back up to dst's integer width, etc.).
  llvm::Type *dst_ty = sym_to_llvm_type(dst_v->type);
  if (dst_ty && res->getType() != dst_ty) {
    if (res->getType()->isIntegerTy() && dst_ty->isIntegerTy()) {
      res = Builder->CreateZExtOrTrunc(res, dst_ty);
    }
  }
  put_result(ctx, dst_v, res);
  return true;
}

// -------------------------------------------------------------
// P_prim_sizeof / P_prim_sizeof_element: compile-time sizes via DataLayout.
// -------------------------------------------------------------

bool emit_send_sizeof(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  if (pn->prim->index != P_prim_sizeof &&
      pn->prim->index != P_prim_sizeof_element) return false;
  if (pn->lvals.n < 1) return false;
  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (o >= pn->rvals.n) return false;
  Sym *outer = pn->rvals.v[o]->type;
  if (!outer) return false;
  Sym *t_sym = outer;
  llvm::Type *dst_ty = sym_to_llvm_type(pn->lvals.v[0]->type);
  if (!dst_ty) return false;
  if (pn->prim->index == P_prim_sizeof_element) {
    // Mirrors cg.cc: prefer outer->element->type; fall back to first
    // field of a Type_RECORD if the element type has no compile-time
    // size; else 0.
    if (outer->element) t_sym = outer->element->type;
    if (t_sym && !t_sym->size && outer->type_kind == Type_RECORD &&
        outer->has.n) {
      t_sym = outer->has.v[0]->type;
    }
    // Mirrors cg.cc's SUM-of-uniform-size case: a generic list whose
    // element type is the union of 2+ distinct types stores each
    // element in one slot sized to fit all of them -- boxed records
    // and other boxed containers (list, str, set, dict, ...) are all
    // one pointer_size; same-width scalars agree too. Emitting 0 made
    // list::append resize with element size 0, so the storage never
    // grew and reads returned null/corrupted at runtime with a clean
    // compile (issue 025 tuple-list soundness bug; recurred as
    // list-of-list vs list-of-record mixing in rubik2, since `list`
    // itself is Type_PRIMITIVE, not Type_RECORD -- the original
    // record-only check rejected a perfectly uniform pointer-sized
    // union).
    if (t_sym && !t_sym->size && t_sym->type_kind == Type_SUM && t_sym->has.n) {
      int common = 0;
      bool uniform = true;
      for (Sym *m : t_sym->has) if (m) {
        // issues/018: this is sizeof_ELEMENT, so a member contributes
        // its ELEMENT's size, not its own. Asking for `mt->size`
        // instead accepted {list, float64} as "uniform" because both
        // are pointer-sized -- and a float64 has no elements at all.
        // The union then got element size 8, the program compiled and
        // ran and printed NOTHING where CPython prints 7.0, while the
        // C backend refused the same program (cg.cc applies the
        // element rule). An EMPTY container imposes no constraint and
        // is skipped, mirroring cg.cc exactly.
        int msz = 0;
        if (m->element) {
          Sym *et = m->element->type ? m->element->type : m->element;
          msz = et->size;
        }
        if (!msz && m->type_kind == Type_RECORD && m->has.n == 0) continue;
        if (!msz && m->type_kind == Type_RECORD && m->has.n)
          msz = m->has.v[0]->type ? m->has.v[0]->type->size : 0;
        if (!msz) { uniform = false; break; }
        if (!common) common = msz;
        else if (common != msz) { uniform = false; break; }
      }
      if (uniform && common) {
        put_result(ctx, pn->lvals.v[0], llvm::ConstantInt::get(dst_ty, common));
        return true;
      }
    }
    // issues/018: mirrors cg.cc. Without this the fallthrough below
    // emitted element size 0 for a {container, scalar} union, which
    // compiled and ran and printed NOTHING where CPython prints 7.0 --
    // a silent wrong answer, while the C backend refused the same
    // program. Shared helper so the two cannot drift and one test
    // .check pins both.
    if (!outer->element)
      cg_fail_unrepresentable_container_union(
          outer, ctx.fn ? ctx.fn->sym : nullptr,
          pn->code && pn->code->ast ? pn->code->ast->pathname() : nullptr,
          pn->code && pn->code->ast ? pn->code->ast->line() : 0);
  }
  // ifa/issues/127: a zero SIZE is never a correct answer here, and this
  // file's own comments record it going wrong twice -- issue 025's
  // tuple-list soundness bug and rubik2, both "emitting 0 made
  // list::append resize with element size 0, so the storage never grew".
  // The C backend hit the same thing a third time on chess in 2026-09-04
  // (`[None] * 0x80` allocated header-only and was written past).
  //
  // An unresolved or unsized element is POINTER-SHAPED in pyc's
  // representation, so it still occupies a pointer slot. Emit that
  // rather than 0.
  uint64_t ptr_sz = TheModule->getDataLayout().getPointerSize();
  const bool is_element = pn->prim->index == P_prim_sizeof_element;
  if (!t_sym) {
    put_result(ctx, pn->lvals.v[0],
               llvm::ConstantInt::get(dst_ty, is_element ? ptr_sz : 0));
    return true;
  }
  llvm::Type *t = sym_to_llvm_type(t_sym);
  if (!t || !t->isSized()) {
    put_result(ctx, pn->lvals.v[0],
               llvm::ConstantInt::get(dst_ty, is_element ? ptr_sz : 0));
    return true;
  }
  uint64_t sz = TheModule->getDataLayout().getTypeAllocSize(t);
  put_result(ctx, pn->lvals.v[0],
             llvm::ConstantInt::get(dst_ty, sz));
  return true;
}

// -------------------------------------------------------------
// P_prim_index_object: indexed load / store.
//   - String: call _CG_char_from_string(obj, idx) → ptr
//   - List (non-vector, non-RECORD): deref _CG_list_ptr (*(ptr*)(obj-8))
//     then GEP into that data buffer.
//   - Vector / RECORD: GEP directly into obj.
// -------------------------------------------------------------

// Return the data pointer for a list: *(ptr*)(l - 8) = _CG_list_ptr(l).
static llvm::Value *load_list_data_ptr(llvm::Value *obj) {
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Value *ptr_field = Builder->CreateGEP(
      i8, obj, llvm::ConstantInt::get(i64, -8), "list_ptr_addr");
  return Builder->CreateLoad(ptr_ty, ptr_field, "list_data");
}

// issues/025: plain (non-slice) indexing had no negative-index
// normalization at all on this backend either (mirrors the C
// backend's fix in cg.cc/pyc_c_runtime.h -- `a[-1]` read/wrote
// out-of-bounds memory instead of counting back from the end).
// String length lives at (s-8) as i64; list length at (l-12) as u32
// (same offsets emit_send_len already reads). idx64: the raw index,
// already sign/zero-extended to i64 by the caller.
static llvm::Value *emit_norm_idx(llvm::Value *obj, llvm::Value *idx64, bool is_string) {
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  llvm::Value *len;
  if (is_string) {
    llvm::Value *off = llvm::ConstantInt::get(i64, -8);
    llvm::Value *header_ptr = Builder->CreateGEP(i8, obj, off);
    len = Builder->CreateLoad(i64, header_ptr, "str_len");
  } else {
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Value *off = llvm::ConstantInt::get(i64, -12);
    llvm::Value *len_addr = Builder->CreateGEP(i8, obj, off, "len_addr");
    llvm::Value *len32 = Builder->CreateLoad(i32, len_addr, "len32");
    len = Builder->CreateZExt(len32, i64, "list_len");
  }
  llvm::Value *is_neg = Builder->CreateICmpSLT(idx64, llvm::ConstantInt::get(i64, 0), "idx_neg");
  llvm::Value *normed = Builder->CreateAdd(idx64, len, "idx_normed");
  return Builder->CreateSelect(is_neg, normed, idx64, "idx");
}

// Same as emit_norm_idx, but for a Type_RECORD receiver (a tuple or
// a fixed-size tuple-list literal) where the "length" is the field
// count -- a compile-time constant (`len`), not something to read
// from memory. Deliberately NOT the runtime -12-offset list-header
// trick emit_norm_idx uses: a real tuple (_CG_prim_tuple) has no
// such header at all (only a fixed-size tuple-list literal,
// _CG_prim_tuple_list, happens to -- confirmed by testing: reading
// a real tuple's nonexistent header as if it were one gave nonsense
// results, not a crash). t->has.n is correct for both shapes since
// it's a static property of the record type either way.
static llvm::Value *emit_norm_idx_const_len(llvm::Value *idx64, int64_t len) {
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Value *is_neg = Builder->CreateICmpSLT(idx64, llvm::ConstantInt::get(i64, 0), "idx_neg");
  llvm::Value *normed = Builder->CreateAdd(idx64, llvm::ConstantInt::get(i64, len), "idx_normed");
  return Builder->CreateSelect(is_neg, normed, idx64, "idx");
}

static llvm::Value *record_field_gep(Sym *t, llvm::Value *obj, llvm::Value *idx, llvm::Type **field_ty);
static llvm::Value *coerce_slot_value(llvm::Value *v, llvm::Type *to);
// The LLVM type a list's elements are stored at: its element Sym's, as the
// C backend's `t->element->type`; `fallback` when the list has none.
static llvm::Type *list_elem_llvm_type(Sym *t, llvm::Type *fallback) {
  Sym *e = t && t->element ? t->element->type : nullptr;
  llvm::Type *et = e ? sym_to_llvm_type(e) : nullptr;
  if (!et || et->isVoidTy()) return fallback;
  return et;
}
// ifa/200 A6: a @vector class's elements follow its struct, as the C
// backend's trailing `v[0]` member does; _CG_prim_clone_vector allocates
// sizeof(struct) + n. Indexing from the object's first byte, as this
// emitter did, read and wrote the class's own fields: a bytearray's
// `length` showed up as its bytes 88-90, and a 27648-byte framebuffer
// overran its 100-byte allocation.
static llvm::Value *vector_data_ptr(Sym *t, llvm::Value *obj) {
  llvm::StructType *st = sym_to_llvm_struct(t);
  if (!st || st->isOpaque()) return obj;
  uint64_t sz = TheModule->getDataLayout().getTypeAllocSize(st);
  return Builder->CreateConstGEP1_64(llvm::Type::getInt8Ty(*TheContext), obj, sz, "vdata");
}
// issues/218: a checked list index (index_object_checked /
// set_index_object_checked). Branches on `idx` outside [-len, len): the
// out-of-range arm calls the raiser FA resolved for the send (leaving the
// IndexError pending for the exception check after the subscript) and
// jumps to `*join`; the in-range arm is left as the insert point. Returns
// false, emitting nothing, for an unchecked send.
// Where the out-of-range arm goes after the raiser, as cg.cc's
// c_oob_begin: never back into the in-range path (a call that may write
// any memory, rejoining it, cost score4 and timsort 11 % each).
// - DIRECT: the exception check that follows (cg_raiser_exc_check_if).
//   The arm branches to that IF's false edge block, which the guard
//   creates and emit_block_terminator then uses; the in-range arm gives
//   the reload's destination null, and the reload move is skipped by
//   emit_pnode's Code_MOVE.
// - RETURN: the function has no exception check, so nothing in it can
//   catch: return at once (ifa/049).
// - otherwise: branch to `*join`, where the caller merges a zero.
static Vec<PNode *> llvm_taken_exc_reloads;
static Map<PNode *, llvm::BasicBlock *> llvm_direct_exc_edge;

static bool emit_list_bounds_guard(EmitCtx &ctx, PNode *pn, llvm::Value *obj, llvm::Value *idx64,
                                   llvm::BasicBlock **oob_bb, llvm::BasicBlock **join, int64_t static_len = -1) {
  if (!pn->prim || !pn->prim->raiser) return false;
  Vec<Fun *> *c = ctx.fn ? ctx.fn->calls.get(pn) : nullptr;
  llvm::Function *rf = (c && c->n == 1 && c->v[0] && c->v[0]->cg_string)
                           ? TheModule->getFunction(c->v[0]->cg_string) : nullptr;
  if (!rf || rf->arg_size() != 0) {
    codegen_fail(pn, "a checked index whose raiser did not resolve to one function");
    return false;
  }
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Value *len;
  if (static_len >= 0)  // a fixed-length list literal (a RECORD): its field count
    len = llvm::ConstantInt::get(i64, static_len);
  else {
    llvm::Value *len_addr = Builder->CreateGEP(i8, obj, llvm::ConstantInt::get(i64, -12), "len_addr");
    len = Builder->CreateZExt(Builder->CreateLoad(i32, len_addr, "len32"), i64, "list_len");
  }
  llvm::Value *is_neg = Builder->CreateICmpSLT(idx64, llvm::ConstantInt::get(i64, 0), "idx_neg");
  llvm::Value *normed = Builder->CreateSelect(is_neg, Builder->CreateAdd(idx64, len), idx64, "idx_chk");
  llvm::Value *oob = Builder->CreateICmpUGE(normed, len, "idx_oob");
  llvm::Function *fn = Builder->GetInsertBlock()->getParent();
  *oob_bb = llvm::BasicBlock::Create(*TheContext, "idx.oob", fn);
  llvm::BasicBlock *ok_bb = llvm::BasicBlock::Create(*TheContext, "idx.ok", fn);
  *join = llvm::BasicBlock::Create(*TheContext, "idx.join", fn);
  llvm::MDBuilder mdb(*TheContext);
  Builder->CreateCondBr(oob, *oob_bb, ok_bb, mdb.createBranchWeights(1, 1 << 20));
  Builder->SetInsertPoint(*oob_bb);
  Builder->CreateCall(rf, {});
  if (PNode *iff = cg_raiser_exc_check_if(ctx.fa, pn)) {
    PNode *m = cg_raiser_exc_reload(pn);
    llvm::BasicBlock *edge = llvm_direct_exc_edge.get(iff);
    if (!edge) {
      edge = llvm::BasicBlock::Create(*TheContext, "f_edge.exc", fn);
      llvm_direct_exc_edge.put(iff, edge);
    }
    Builder->CreateBr(edge);
    (*join)->eraseFromParent();
    *join = nullptr;
    *oob_bb = nullptr;
    llvm_taken_exc_reloads.set_add(m);
    Builder->SetInsertPoint(ok_bb);
    llvm::Type *ty = sym_to_llvm_type(m->rvals[0]->type);
    if (!ty) ty = llvm::PointerType::getUnqual(*TheContext);
    put_result(ctx, m->lvals[0], llvm::Constant::getNullValue(ty));
    return true;
  }
  if (!cg_raiser_exc_reload(pn) && ctx.fn && !cg_fun_has_exc_check(ctx.fn) && !ctx.fn->sym->is_async &&
      !ctx.fn->sym->is_generator) {
    llvm::Type *ret_ty = ctx.llvm_fn->getReturnType();
    if (ret_ty->isVoidTy())
      Builder->CreateRetVoid();
    else
      Builder->CreateRet(llvm::Constant::getNullValue(ret_ty));
    (*join)->eraseFromParent();
    *join = nullptr;
    *oob_bb = nullptr;
    Builder->SetInsertPoint(ok_bb);
    return true;
  }
  *oob_bb = Builder->GetInsertBlock();
  Builder->CreateBr(*join);
  Builder->SetInsertPoint(ok_bb);
  return true;
}

// issues/219: the storage whose address marks a None-able field unset
// (CG_UNSET_SENTINEL), one per module.
static llvm::Constant *llvm_unset_sentinel() {
  if (llvm::GlobalVariable *g = TheModule->getGlobalVariable(CG_UNSET_SENTINEL_NAME, true)) return g;
  llvm::Type *ty = llvm::ArrayType::get(llvm::Type::getInt8Ty(*TheContext), 8);
  auto *g = new llvm::GlobalVariable(*TheModule, ty, false, llvm::GlobalValue::InternalLinkage,
                                     llvm::Constant::getNullValue(ty), CG_UNSET_SENTINEL_NAME);
  g->setAlignment(llvm::Align(8));
  return g;
}

// issues/219: a new object's None-able fields that its class may leave
// unset start as the sentinel (CG_UNSET_SENTINEL).
static void llvm_unset_stamp(Sym *t, llvm::StructType *st, llvm::Value *obj) {
  if (!t || !st || t->type_kind != Type_RECORD) return;
  for (int i = 0; i < t->has.n; i++)
    if (t->has[i]->type && cg_unset_repr(t, i) == CG_UNSET_SENTINEL)  // a field with no type has no storage
      Builder->CreateStore(llvm_unset_sentinel(), Builder->CreateStructGEP(st, obj, llvm_fld(t, i)));
}

// issues/219: the address of the `__pyc_set` word holding field `i`'s bit.
static llvm::Value *llvm_unset_word(llvm::StructType *st, Sym *s, llvm::Value *obj, int i) {
  llvm::Value *words = Builder->CreateStructGEP(st, obj, llvm_fld(s, s->has.n), "set_words");
  llvm::Type *wty = st->getElementType(llvm_fld(s, s->has.n));
  return Builder->CreateConstInBoundsGEP2_32(wty, words, 0, cg_unset_bit(s, i) / 64, "set_word_addr");
}

// issues/219: before a checked read of `field`, test the field's set bit in
// each class of the receiver that may lack it (by the class tag when the
// receiver may be of several). Clear, the arm calls the raiser with
// CPython's message and leaves as a checked subscript's out-of-range arm
// does (emit_list_bounds_guard): to the exception check that follows, or by
// returning when the function has none; otherwise it rejoins, reading the
// zero the field holds. Emits nothing when the read cannot find it unset.
// issues/219: i1, true when field `i` of `obj`, an object of class `t`, is
// unset, by how the field represents "unset" (cg_unset_repr).
static llvm::Value *llvm_unset_cond(Sym *t, int i, llvm::Value *obj) {
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::StructType *st = sym_to_llvm_struct(t);
  int repr = cg_unset_repr(t, i);
  if (repr == CG_UNSET_NULL || repr == CG_UNSET_SENTINEL) {
    llvm::Value *fv = Builder->CreateLoad(ptr_ty, Builder->CreateStructGEP(st, obj, llvm_fld(t, i)), "field");
    llvm::Value *mark = repr == CG_UNSET_NULL ? (llvm::Value *)llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext))
                                              : llvm_unset_sentinel();
    return Builder->CreateICmpEQ(fv, mark, "unset");
  }
  llvm::Value *w = Builder->CreateLoad(i64, llvm_unset_word(st, t, obj, i), "set_word");
  llvm::Value *bit = Builder->CreateAnd(w, llvm::ConstantInt::get(i64, 1ull << (cg_unset_bit(t, i) % 64)));
  return Builder->CreateICmpEQ(bit, llvm::ConstantInt::get(i64, 0), "unset");
}

// issues/219: `hasattr(x, "f")`, by cg_has_attr_plan (as cg.cc's
// c_prim_has_attr): None answers no, then the class's tag chooses the arm,
// so no arm reads through another class's layout.
static bool emit_has_attr(EmitCtx &ctx, PNode *pn) {
  Var *x = pn->rvals[2], *r = pn->lvals.n ? pn->lvals[0] : nullptr;
  if (!r || !r->live) return true;
  Vec<Sym *> types;
  Vec<int> answer, index;
  bool nil, by_tag;
  cchar *why;
  if (!cg_has_attr_plan(pn, types, answer, index, &nil, &by_tag, &why)) {
    codegen_fail(pn, "hasattr cannot be compiled: %s (issues/219)", why);
    return true;
  }
  llvm::Type *i1 = llvm::Type::getInt1Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Type *rty = sym_to_llvm_type(r->type);
  auto as_result = [&](llvm::Value *b) -> llvm::Value * {
    if (rty && rty->isIntegerTy() && rty != i1) return Builder->CreateZExt(b, rty);
    return b;
  };
  bool all_static = !by_tag && (!types.n || answer[0] != CG_HAS_TEST);
  if (all_static && (!nil || !types.n || answer[0] == CG_HAS_NO)) {
    put_result(ctx, r, as_result(llvm::ConstantInt::get(i1, types.n && answer[0] == CG_HAS_YES)));
    return true;
  }
  llvm::Value *obj = value_for_var(ctx, x);
  if (!obj) return false;
  llvm::Function *fn = Builder->GetInsertBlock()->getParent();
  llvm::BasicBlock *done = llvm::BasicBlock::Create(*TheContext, "hasattr.done", fn);
  std::vector<std::pair<llvm::Value *, llvm::BasicBlock *>> in;
  if (nil) {
    llvm::BasicBlock *some = llvm::BasicBlock::Create(*TheContext, "hasattr.obj", fn);
    in.push_back({llvm::ConstantInt::getFalse(*TheContext), Builder->GetInsertBlock()});
    Builder->CreateCondBr(Builder->CreateICmpEQ(obj, llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext))),
                          done, some);
    Builder->SetInsertPoint(some);
  }
  llvm::Value *tag = by_tag ? Builder->CreateLoad(ptr_ty, obj, "classtag") : nullptr;
  for (int k = 0; k < types.n; k++) {
    llvm::BasicBlock *next = nullptr;
    if (by_tag && k + 1 < types.n) {
      llvm::BasicBlock *hit = llvm::BasicBlock::Create(*TheContext, "hasattr.class", fn);
      next = llvm::BasicBlock::Create(*TheContext, "hasattr.next", fn);
      Builder->CreateCondBr(Builder->CreateICmpEQ(tag, get_classtag_global(types[k]), "tagcmp"), hit, next);
      Builder->SetInsertPoint(hit);
    }
    llvm::Value *v = answer[k] == CG_HAS_TEST ? Builder->CreateNot(llvm_unset_cond(types[k], index[k], obj))
                                              : (llvm::Value *)llvm::ConstantInt::get(i1, answer[k] == CG_HAS_YES);
    in.push_back({v, Builder->GetInsertBlock()});
    Builder->CreateBr(done);
    if (!by_tag) break;
    if (next) Builder->SetInsertPoint(next);
  }
  if (!types.n) {
    in.push_back({llvm::ConstantInt::getFalse(*TheContext), Builder->GetInsertBlock()});
    Builder->CreateBr(done);
  }
  Builder->SetInsertPoint(done);
  llvm::PHINode *phi = Builder->CreatePHI(i1, (unsigned)in.size(), "hasattr");
  for (auto &p : in) phi->addIncoming(p.first, p.second);
  put_result(ctx, r, as_result(phi));
  return true;
}

static void emit_unset_guard(EmitCtx &ctx, PNode *pn, llvm::Value *obj, cchar *field) {
  Fun *rfun = ctx.fn ? cg_unset_raiser(ctx.fn, pn) : nullptr;
  if (!rfun) return;
  Vec<Sym *> cls;
  Vec<int> idx;
  bool by_tag = false;
  cg_unset_arms(pn, field, cls, idx, &by_tag);
  if (!cls.n) return;
  llvm::Function *rf = rfun->cg_string ? TheModule->getFunction(rfun->cg_string) : nullptr;
  if (!rf || rf->arg_size() != 1) {
    codegen_fail(pn, "a checked attribute read whose raiser did not resolve to one function (issues/219)");
    return;
  }
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Function *fn = Builder->GetInsertBlock()->getParent();
  llvm::BasicBlock *unset_bb = llvm::BasicBlock::Create(*TheContext, "attr.unset", fn);
  llvm::BasicBlock *ok_bb = llvm::BasicBlock::Create(*TheContext, "attr.set", fn);
  llvm::MDBuilder mdb(*TheContext);
  llvm::Value *tag = by_tag ? Builder->CreateLoad(ptr_ty, obj, "classtag") : nullptr;
  std::vector<std::pair<llvm::Value *, llvm::BasicBlock *>> msgs;
  for (int k = 0; k < cls.n; k++) {
    llvm::BasicBlock *next_bb = k + 1 < cls.n ? llvm::BasicBlock::Create(*TheContext, "attr.next", fn) : ok_bb;
    if (by_tag) {
      llvm::BasicBlock *hit_bb = llvm::BasicBlock::Create(*TheContext, "attr.class", fn);
      Builder->CreateCondBr(Builder->CreateICmpEQ(tag, get_classtag_global(cls[k]), "tagcmp"), hit_bb, next_bb);
      Builder->SetInsertPoint(hit_bb);
    }
    llvm::Value *unset = llvm_unset_cond(cls[k], idx[k], obj);
    msgs.push_back({materialize_pyc_string(cg_unset_message(cls[k], field), -1), Builder->GetInsertBlock()});
    Builder->CreateCondBr(unset, unset_bb, by_tag ? next_bb : ok_bb, mdb.createBranchWeights(1, 1 << 20));
    if (k + 1 < cls.n) Builder->SetInsertPoint(next_bb);
    if (!by_tag) break;
  }
  Builder->SetInsertPoint(unset_bb);
  llvm::PHINode *msg = Builder->CreatePHI(ptr_ty, (unsigned)msgs.size(), "attr_msg");
  for (auto &m : msgs) msg->addIncoming(m.first, m.second);
  Builder->CreateCall(rf, {msg});
  if (PNode *iff = cg_raiser_exc_check_if(ctx.fa, pn)) {
    PNode *m = cg_raiser_exc_reload(pn);
    llvm::BasicBlock *edge = llvm_direct_exc_edge.get(iff);
    if (!edge) {
      edge = llvm::BasicBlock::Create(*TheContext, "f_edge.exc", fn);
      llvm_direct_exc_edge.put(iff, edge);
    }
    Builder->CreateBr(edge);
    llvm_taken_exc_reloads.set_add(m);
    Builder->SetInsertPoint(ok_bb);
    llvm::Type *ty = sym_to_llvm_type(m->rvals[0]->type);
    if (!ty) ty = ptr_ty;
    put_result(ctx, m->lvals[0], llvm::Constant::getNullValue(ty));
    return;
  }
  if (!cg_raiser_exc_reload(pn) && !cg_fun_has_exc_check(ctx.fn) && !ctx.fn->sym->is_async &&
      !ctx.fn->sym->is_generator) {
    llvm::Type *ret_ty = ctx.llvm_fn->getReturnType();
    if (ret_ty->isVoidTy())
      Builder->CreateRetVoid();
    else
      Builder->CreateRet(llvm::Constant::getNullValue(ret_ty));
  } else
    Builder->CreateBr(ok_bb);
  Builder->SetInsertPoint(ok_bb);
}

// Ends the in-range arm at `join`, if the out-of-range arm rejoins.
static void bounds_guard_join(llvm::BasicBlock *join) {
  if (!join) return;
  Builder->CreateBr(join);
  Builder->SetInsertPoint(join);
}

void emit_none_check(EmitCtx &ctx, Var *recv, cchar *sel);

bool emit_send_index_load(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_index_object)
    return false;
  if (pn->lvals.n < 1) return false;
  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (pn->rvals.n < o + 2) return false;
  llvm::Value *obj = value_for_var(ctx, pn->rvals.v[o]);
  llvm::Value *idx = value_for_var(ctx, pn->rvals.v[o + 1]);
  if (!obj || !idx) return false;
  Var *dst_v = pn->lvals.v[0];
  if (!dst_v || !dst_v->type) return false;
  llvm::Type *elem_ty = sym_to_llvm_type(dst_v->type);
  if (!elem_ty || elem_ty->isVoidTy())
    elem_ty = llvm::Type::getInt64Ty(*TheContext);

  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  if (!idx->getType()->isIntegerTy()) {
    codegen_fail(pn, "list index is not an integer type (ifa/102)");
  }
  if (!idx->getType()->isIntegerTy(64))
    idx = Builder->CreateSExtOrTrunc(idx, i64);

  Sym *t = pn->rvals.v[o]->type;

  // String: _CG_char_from_string(obj, (int)idx) → ptr
  if (t && sym_string && sym_string->specializers.set_in(t)) {
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Value *idx_normed = emit_norm_idx(obj, idx, /*is_string=*/true);
    llvm::Value *idx32 = Builder->CreateTrunc(idx_normed, i32);
    llvm::FunctionCallee fn = TheModule->getOrInsertFunction(
        "_CG_char_from_string",
        llvm::FunctionType::get(ptr_ty, {ptr_ty, i32}, false));
    llvm::Value *result = Builder->CreateCall(fn, {obj, idx32});
    put_result(ctx, dst_v, result);
    return true;
  }

  // bytes: _CG_int_from_string(obj, (int)idx) → i64. Shares str's exact
  // buffer layout (emit_norm_idx's is_string=true header-offset read is
  // valid for bytes too) but CPython's `bytes[i]` yields a plain int, not
  // a length-1 object, so no allocation, unlike the string case above.
  if (t && sym_bytes && sym_bytes->specializers.set_in(t)) {
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Type *i64ty = llvm::Type::getInt64Ty(*TheContext);
    llvm::Value *idx_normed = emit_norm_idx(obj, idx, /*is_string=*/true);
    llvm::Value *idx32 = Builder->CreateTrunc(idx_normed, i32);
    llvm::FunctionCallee fn = TheModule->getOrInsertFunction(
        "_CG_int_from_string",
        llvm::FunctionType::get(i64ty, {llvm::PointerType::getUnqual(*TheContext), i32}, false));
    llvm::Value *result = Builder->CreateCall(fn, {obj, idx32});
    put_result(ctx, dst_v, result);
    return true;
  }

  // Closure (Type_FUN, a struct: its function, then its captures): a
  // constant index is a struct slot, as a call unpacks it (langwb's
  // `closure_capture(c, k)` reads slot k + 1). Not a list.
  // A value that may be a closure of several functions (a SUM of closure
  // types): the slot is read the same way when it is at the same offset,
  // with the same type, in each of them.
  Sym *ct = closure_fun_type(pn->rvals.v[o]);
  Var *ov = pn->rvals.v[o];
  if (!ct && ov && ov->type && ov->type->type_kind == Type_SUM) {
    std::vector<Sym *> cts;
    for (Sym *m : ov->type->has) {
      if (m && m->type_kind == Type_FUN && !m->fun && m->has.n) cts.push_back(m);
      else if (m != sym_nil_type) { cts.clear(); break; }
    }
    auto *ci = llvm::dyn_cast<llvm::ConstantInt>(idx);
    if (!cts.empty() && ci) {
      const llvm::DataLayout &dl = TheModule->getDataLayout();
      int64_t k = ci->getSExtValue();
      bool same = true;
      llvm::StructType *s0 = sym_to_llvm_struct(cts[0]);
      for (Sym *m : cts) {
        llvm::StructType *sm = sym_to_llvm_struct(m);
        if (!s0 || !sm || k < 0 || k >= (int64_t)sm->getNumElements() || k >= (int64_t)s0->getNumElements() ||
            sm->getElementType((unsigned)k) != s0->getElementType((unsigned)k) ||
            dl.getStructLayout(sm)->getElementOffset((unsigned)k) != dl.getStructLayout(s0)->getElementOffset((unsigned)k)) {
          same = false;
          break;
        }
      }
      if (!same) {
        codegen_fail(pn, "a closure's slot is at the same place in each closure it may be");
        return false;
      }
      ct = cts[0];
    }
  }
  if (ct) {
    llvm::StructType *cs = sym_to_llvm_struct(ct);
    auto *ci = llvm::dyn_cast<llvm::ConstantInt>(idx);
    if (!cs || !ci || ci->getSExtValue() < 0 ||
        ci->getSExtValue() >= (int64_t)cs->getNumElements()) {
      codegen_fail(pn, "a closure is indexed by a constant in range");
      return false;
    }
    unsigned i = (unsigned)ci->getSExtValue();
    if (ov && ov->type && ov->type->type_kind == Type_SUM && ov->type->has.in(sym_nil_type))
      emit_none_check(ctx, ov, "__call__");  // issues/255
    llvm::Value *gep = Builder->CreateStructGEP(cs, obj, i);
    llvm::Value *loaded = Builder->CreateLoad(cs->getElementType(i), gep,
                                              cg_get_string(dst_v) ? cg_get_string(dst_v) : "");
    put_result(ctx, dst_v, coerce_slot_value(loaded, elem_ty));
    return true;
  }

  // List (not vector, not RECORD): GEP through _CG_list_ptr(obj)
  if (t && !t->is_vector && t->type_kind != Type_RECORD) {
    if (cchar *why = cg_record_stride_read_refusal(t, dst_v->type)) {
      // ifa/217: as cg.cc, a constant index over a union of tuples laid out
      // alike up to the field is a field read at that offset.
      Var *iv = pn->rvals.v[o + 1];
      Sym *rec = iv && iv->sym && iv->sym->constant ? cg_union_record_field_plan(t, atoi(iv->sym->constant)) : nullptr;
      llvm::Type *field_ty = nullptr;
      llvm::Value *fgep = rec ? record_field_gep(rec, obj, idx, &field_ty) : nullptr;
      if (!fgep) codegen_fail(pn, "%s", why);
      put_result(ctx, dst_v, coerce_slot_value(Builder->CreateLoad(field_ty, fgep), elem_ty));
      return true;
    }
    llvm::BasicBlock *oob_bb = nullptr, *join = nullptr;
    bool checked = emit_list_bounds_guard(ctx, pn, obj, idx, &oob_bb, &join);
    llvm::Value *data = load_list_data_ptr(obj);
    llvm::Value *idx_normed = emit_norm_idx(obj, idx, /*is_string=*/false);
    // ifa/200 A6: the element's storage type is the LIST's element type
    // (cg.cc reads `t->element->type`), converted to the destination by
    // value, not the destination's type: those differ when a permissive
    // widening made one of them float.
    llvm::Type *store_ty = list_elem_llvm_type(t, elem_ty);
    llvm::Value *gep = Builder->CreateGEP(store_ty, data, idx_normed);
    llvm::Value *loaded = Builder->CreateLoad(
        store_ty, gep, cg_get_string(dst_v) ? cg_get_string(dst_v) : "");
    llvm::Value *res = slot_store_cast(loaded, elem_ty);
    if (checked && join) {
      // Out of range, the destination is the element type's zero.
      llvm::BasicBlock *ok_end = Builder->GetInsertBlock();
      bounds_guard_join(join);
      llvm::PHINode *phi = Builder->CreatePHI(res->getType(), 2, "idx.val");
      phi->addIncoming(llvm::Constant::getNullValue(res->getType()), oob_bb);
      phi->addIncoming(res, ok_end);
      res = phi;
    }
    put_result(ctx, dst_v, res);
    return true;
  }

  // Vector / RECORD: direct GEP into obj. A non-vector Type_RECORD
  // reaching here is a real tuple or a fixed-size tuple-list literal
  // (`a = [1,2,3]`) -- t->has.n (field count) is its length either
  // way, a compile-time constant. A true @vector class (bytearray)
  // has no such static length -- its length is a runtime struct
  // field (`self.length`), not generically discoverable here, so
  // it's excluded (still-open gap, issues/025).
  llvm::Value *idx_use = idx;
  // issues/218: a checked read of a fixed-length list literal.
  llvm::BasicBlock *rec_oob = nullptr, *rec_join = nullptr;
  bool rec_checked = t && !t->is_vector && t->type_kind == Type_RECORD &&
                     emit_list_bounds_guard(ctx, pn, obj, idx, &rec_oob, &rec_join, t->has.n);
  auto rec_result = [&](llvm::Value *res) {
    if (rec_checked && rec_join) {
      llvm::BasicBlock *ok_end = Builder->GetInsertBlock();
      bounds_guard_join(rec_join);
      llvm::PHINode *phi = Builder->CreatePHI(res->getType(), 2, "idx.val");
      phi->addIncoming(llvm::Constant::getNullValue(res->getType()), rec_oob);
      phi->addIncoming(res, ok_end);
      res = phi;
    }
    put_result(ctx, dst_v, res);
  };
  if (t && !t->is_vector) idx_use = emit_norm_idx_const_len(idx, t->has.n);
  llvm::Type *field_ty = nullptr;
  if (llvm::Value *fgep = record_field_gep(t, obj, idx_use, &field_ty)) {
    llvm::Value *loaded = coerce_slot_value(Builder->CreateLoad(field_ty, fgep), elem_ty);
    rec_result(loaded);
    return true;
  }
  if (t && t->is_vector) {
    llvm::Type *store_ty = list_elem_llvm_type(t, elem_ty);
    llvm::Value *gep = Builder->CreateGEP(store_ty, vector_data_ptr(t, obj), idx_use);
    llvm::Value *loaded = Builder->CreateLoad(store_ty, gep, cg_get_string(dst_v) ? cg_get_string(dst_v) : "");
    put_result(ctx, dst_v, slot_store_cast(loaded, elem_ty));
    return true;
  }
  llvm::Value *gep = Builder->CreateGEP(elem_ty, obj, idx_use);
  llvm::Value *loaded = Builder->CreateLoad(
      elem_ty, gep, cg_get_string(dst_v) ? cg_get_string(dst_v) : "");
  rec_result(loaded);
  return true;
}

// A constant index into a RECORD (a tuple's fixed fields) addresses the
// record's own struct slot. Indexing it as an array of the element's
// type is right only when every field has the same width: an
// (int, bool) tuple, `{ i64, i1 }`, read field 1 at byte offset 1 instead
// of 8, so `mk(True)` built `(2, False)` (sunfish's transposition-table
// keys `(pos, (depth, root))` never matched). Returns the slot's address
// and its LLVM type, or null when the index is not a constant in range.
static llvm::Value *record_field_gep(Sym *t, llvm::Value *obj, llvm::Value *idx, llvm::Type **field_ty) {
  if (!t || t->is_vector || t->type_kind != Type_RECORD) return nullptr;
  auto *ci = llvm::dyn_cast<llvm::ConstantInt>(idx);
  if (!ci) return nullptr;
  int64_t i = ci->getSExtValue();
  if (i < 0) i += t->has.n;
  if (i < 0 || i >= t->has.n) return nullptr;
  if (!llvm_member_exists(t, (int)i)) return nullptr;  // ifa/201
  llvm::StructType *st = sym_to_llvm_struct(t);
  if (!st || st->isOpaque()) return nullptr;
  unsigned slot = (unsigned)llvm_fld(t, (int)i);
  if (slot >= st->getNumElements()) return nullptr;
  *field_ty = st->getElementType(slot);
  return Builder->CreateStructGEP(st, obj, slot);
}

// Convert between a record slot's LLVM type and a value's.
static llvm::Value *coerce_slot_value(llvm::Value *v, llvm::Type *to) {
  llvm::Type *from = v->getType();
  if (from == to) return v;
  if (llvm::Value *a = nil_scalar_adapt(v, to)) return a;  // issues/048
  if (from->isIntegerTy() && to->isIntegerTy()) {
    if (from->isIntegerTy(1)) return Builder->CreateZExt(v, to);
    if (to->isIntegerTy(1)) return Builder->CreateICmpNE(v, llvm::ConstantInt::get(from, 0));
    return Builder->CreateSExtOrTrunc(v, to);
  }
  if (from->isPointerTy() && to->isIntegerTy()) return Builder->CreatePtrToInt(v, to);
  if (from->isIntegerTy() && to->isPointerTy()) return Builder->CreateIntToPtr(v, to);
  if (from->isFloatingPointTy() && to->isFloatingPointTy()) return Builder->CreateFPCast(v, to);
  // ifa/200 A5: a value conversion, as C's assignment does, not a bit
  // reinterpretation (an i64 BitCast to double reads 1 as 5e-324).
  if (from->isIntegerTy() != to->isIntegerTy() && (from->isFloatingPointTy() || to->isFloatingPointTy()))
    return slot_store_cast(v, to);
  return Builder->CreateBitCast(v, to);
}

bool emit_send_index_store(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_set_index_object)
    return false;
  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (pn->rvals.n < o + 3) return false;
  llvm::Value *obj = value_for_var(ctx, pn->rvals.v[o]);
  llvm::Value *idx = value_for_var(ctx, pn->rvals.v[o + 1]);
  llvm::Value *val =
      value_for_var(ctx, pn->rvals.v[prim_operand_end(pn->prim, pn->rvals.n) - 1]);  // issues/218
  if (!obj || !idx || !val) return false;
  llvm::Type *elem_ty = val->getType();
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  if (!idx->getType()->isIntegerTy()) {
    codegen_fail(pn, "list index is not an integer type (ifa/102)");
  }
  if (!idx->getType()->isIntegerTy(64))
    idx = Builder->CreateSExtOrTrunc(idx, i64);

  Sym *t = pn->rvals.v[o]->type;

  // List: GEP through _CG_list_ptr(obj)
  if (t && !t->is_vector && t->type_kind != Type_RECORD &&
      !(sym_string && sym_string->specializers.set_in(t))) {
    llvm::BasicBlock *oob_bb = nullptr, *join = nullptr;
    bool checked = emit_list_bounds_guard(ctx, pn, obj, idx, &oob_bb, &join);
    llvm::Value *data = load_list_data_ptr(obj);
    llvm::Value *idx_normed = emit_norm_idx(obj, idx, /*is_string=*/false);
    // ifa/200 A6: store at the LIST's element type, converting the value
    // as C's `= (ety)val` does. Storing at the value's own type wrote an
    // int's bits into a float list (`m[3][3] = 1` read back as 5e-324,
    // which zeroed every softrender matrix).
    llvm::Type *store_ty = list_elem_llvm_type(t, elem_ty);
    llvm::Value *gep = Builder->CreateGEP(store_ty, data, idx_normed);
    Builder->CreateStore(slot_store_cast(val, store_ty), gep);
    if (checked) bounds_guard_join(join);
    return true;
  }

  // Vector / RECORD: same normalization (and the same @vector
  // exclusion) as emit_send_index_load's fallback above.
  llvm::Value *idx_use = idx;
  // issues/218: a checked store into a fixed-length list literal.
  llvm::BasicBlock *rec_oob = nullptr, *rec_join = nullptr;
  bool rec_checked = t && !t->is_vector && t->type_kind == Type_RECORD &&
                     emit_list_bounds_guard(ctx, pn, obj, idx, &rec_oob, &rec_join, t->has.n);
  auto rec_done = [&]() {
    if (!rec_checked) return;
    bounds_guard_join(rec_join);
  };
  if (t && !t->is_vector) idx_use = emit_norm_idx_const_len(idx, t->has.n);
  llvm::Type *field_ty = nullptr;
  if (llvm::Value *fgep = record_field_gep(t, obj, idx_use, &field_ty)) {
    Builder->CreateStore(coerce_slot_value(val, field_ty), fgep);
    rec_done();
    return true;
  }
  if (t && t->is_vector) {
    llvm::Type *store_ty = list_elem_llvm_type(t, elem_ty);
    llvm::Value *gep = Builder->CreateGEP(store_ty, vector_data_ptr(t, obj), idx_use);
    Builder->CreateStore(slot_store_cast(val, store_ty), gep);
    return true;
  }
  llvm::Value *gep = Builder->CreateGEP(elem_ty, obj, idx_use);
  Builder->CreateStore(val, gep);
  rec_done();
  return true;
}

// -------------------------------------------------------------
// P_prim_coerce: type conversion.
// rvals[n-2] = target-type Sym, rvals[n-1] = source value.
// Emits the appropriate SExtOrTrunc / ZExtOrTrunc / FPToSI /
// SIToFP / PtrToInt / IntToPtr based on src and dst LLVM types.
static bool emit_send_coerce(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_coerce) return false;
  if (pn->rvals.n < 2 || pn->lvals.n < 1) return false;
  Var *tgt_var = pn->rvals.v[pn->rvals.n - 2];
  Var *src_var = pn->rvals.v[pn->rvals.n - 1];
  Var *dst_var = pn->lvals.v[0];
  if (!tgt_var || !tgt_var->sym || !src_var || !dst_var) return false;
  Sym *tgt_sym = tgt_var->sym->is_meta_type
                     ? tgt_var->sym->meta_type
                     : tgt_var->sym;
  tgt_sym = unalias_type(tgt_sym);
  if (!tgt_sym) return false;
  llvm::Type *dst_ty = sym_to_llvm_type(tgt_sym);
  llvm::Value *src = value_for_var(ctx, src_var);
  if (!dst_ty || !src) return false;

  // String source -> numeric target: `float("...")` / `int("...")`.
  // A raw ptr->fp/int conversion is meaningless (and fails LLVM
  // verification); route through the runtime parser, mirroring the C
  // backend's emit_send_coerce (issue 025, path_tracing's
  // `float("inf")`).
  {
    Sym *sst = src_var->type;
    bool src_is_string = sst && (sst == sym_string || sym_string->specializers.set_in(sst));
    if (src_is_string && tgt_sym->num_kind) {
      llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
      bool to_float = tgt_sym->num_kind == IF1_NUM_KIND_FLOAT;
      llvm::Type *ret_ty = to_float ? (llvm::Type *)llvm::Type::getDoubleTy(*TheContext)
                                     : (llvm::Type *)llvm::Type::getInt64Ty(*TheContext);
      llvm::FunctionCallee fn = TheModule->getOrInsertFunction(
          to_float ? "_CG_str_to_float64" : "_CG_str_to_int64",
          llvm::FunctionType::get(ret_ty, {ptr_ty}, false));
      llvm::Value *res = Builder->CreateCall(fn, {src});
      // Narrow/convert to the exact destination numeric type.
      if (res->getType() != dst_ty) {
        if (to_float)
          res = dst_ty->isFloatingPointTy() ? Builder->CreateFPCast(res, dst_ty) : Builder->CreateFPToSI(res, dst_ty);
        else
          res = dst_ty->isIntegerTy() ? int_width_cast(res, dst_ty) : Builder->CreateSIToFP(res, dst_ty);
      }
      put_result(ctx, dst_var, res);
      return true;
    }
  }

  llvm::Type *src_ty = src->getType();
  Sym *src_sym = src_var->type ? unalias_type(src_var->type) : nullptr;
  bool src_unsigned = src_sym && src_sym->num_kind == IF1_NUM_KIND_UINT;
  llvm::Value *res = src;
  if (src_ty != dst_ty) {
    if (src_ty->isIntegerTy() && dst_ty->isIntegerTy()) {
      // Narrowing to i1: use icmp ne instead of trunc to preserve truthiness.
      // Trunc keeps only the LSB, so bool(10) → 0 → False (wrong).
      if (dst_ty->isIntegerTy(1)) {
        res = Builder->CreateICmpNE(src,
            llvm::ConstantInt::get(src_ty, 0));
      } else if (src_ty->isIntegerTy(1) || src_unsigned) {
        // Widening FROM i1 (bool) must ZERO-extend: bool is an
        // unsigned 0/1 value, so sign-extending True (i1 1) would
        // yield all-ones = -1 (`int(True) == -1` on the LLVM backend).
        // ifa/200 A6: so must an unsigned SOURCE Sym. LLVM's integer
        // types carry no sign, so the Sym is what says it: a bytearray
        // element is a uint8 (`__pyc_char__`), and SExt read byte 188
        // back as -68, which is how softrender's texels went wrong.
        res = Builder->CreateZExtOrTrunc(src, dst_ty);
      } else {
        res = Builder->CreateSExtOrTrunc(src, dst_ty);
      }
    } else if (src_ty->isIntegerTy() && dst_ty->isFloatingPointTy()) {
      res = src_unsigned ? Builder->CreateUIToFP(src, dst_ty) : Builder->CreateSIToFP(src, dst_ty);
    } else if (src_ty->isFloatingPointTy() && dst_ty->isIntegerTy()) {
      res = Builder->CreateFPToSI(src, dst_ty);
    } else if (src_ty->isFloatingPointTy() && dst_ty->isFloatingPointTy()) {
      if (src_ty->getPrimitiveSizeInBits() <
          dst_ty->getPrimitiveSizeInBits()) {
        res = Builder->CreateFPExt(src, dst_ty);
      } else {
        res = Builder->CreateFPTrunc(src, dst_ty);
      }
    } else if (src_ty->isPointerTy() && dst_ty->isIntegerTy()) {
      res = Builder->CreatePtrToInt(src, dst_ty);
    } else if (src_ty->isIntegerTy() && dst_ty->isPointerTy()) {
      res = Builder->CreateIntToPtr(src, dst_ty);
    }
  }
  put_result(ctx, dst_var, res);
  return true;
}

// -------------------------------------------------------------
// P_prim_is / P_prim_isinstance: pointer identity and None checks.
//   prim_is(a, b)           → icmp eq ptr a, b
//   prim_isinstance(x, nil) → icmp eq ptr x, null
// The IF1 SEND shape is `(__primitive, "is"/"isinstance",
// arg0, arg1)` with operands at rvals[2] and rvals[3].
static bool emit_send_is(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  if (pn->prim->index != P_prim_is &&
      pn->prim->index != P_prim_isinstance) return false;
  if (pn->lvals.n < 1 || pn->rvals.n < 4) return false;
  Var *dst_var = pn->lvals.v[0];
  Var *lhs_var = pn->rvals.v[2];
  Var *rhs_var = pn->rvals.v[3];
  if (!dst_var || !lhs_var || !rhs_var) return false;
  llvm::Value *lhs = value_for_var(ctx, lhs_var);
  if (!lhs) return false;
  // issues/048: a `{None, S}` operand is None by its flag.
  if (is_nil_scalar_llvm_type(lhs->getType()) || cg_nil_scalar(rhs_var)) {
    auto none_flag = [&](llvm::Value *v) -> llvm::Value * {
      return Builder->CreateICmpNE(Builder->CreateExtractValue(v, 1), Builder->getInt8(0), "isnone");
    };
    llvm::Value *res = nullptr;
    bool rhs_nil = rhs_var->sym && (rhs_var->sym == sym_nil_type || rhs_var->sym->meta_type == sym_nil_type ||
                                     rhs_var->sym == sym_nil || rhs_var->type == sym_nil_type);
    if (pn->prim->index == P_prim_isinstance) {
      if (!is_nil_scalar_llvm_type(lhs->getType())) return false;
      if (rhs_nil)
        res = none_flag(lhs);
      else {
        bool nil_test = false, guard_null = false;
        Vec<Sym *> concrete;
        int decided = cg_isinstance_plan(pn, nil_test, guard_null, concrete);
        if (decided >= 0)
          res = decided ? Builder->getTrue() : Builder->getFalse();
        else if (nil_test)
          res = Builder->CreateNot(none_flag(lhs));
        else
          codegen_fail(pn, "isinstance on a {None, scalar} value has no plan (issues/048)");
      }
    } else {
      // Identity on a scalar is equality: the flags agree, then the values.
      llvm::Value *rhs = rhs_nil ? nullptr : value_for_var(ctx, rhs_var);
      if (!rhs_nil && !rhs) return false;
      auto parts = [&](llvm::Value *v, bool nil, llvm::Value *&flag, llvm::Value *&val) {
        if (nil) { flag = Builder->getTrue(); val = nullptr; }
        else if (is_nil_scalar_llvm_type(v->getType())) { flag = none_flag(v); val = Builder->CreateExtractValue(v, 0); }
        else { flag = Builder->getFalse(); val = v; }
      };
      llvm::Value *fa, *va, *fb, *vb;
      bool lhs_nil = lhs_var->sym == sym_nil || lhs_var->type == sym_nil_type;
      parts(lhs, lhs_nil, fa, va);
      parts(rhs, rhs_nil, fb, vb);
      llvm::Value *same = Builder->CreateICmpEQ(fa, fb);
      llvm::Value *eqv = Builder->getFalse();
      if (va && vb) {
        if (va->getType() != vb->getType()) vb = slot_store_cast(vb, va->getType());
        eqv = va->getType()->isFloatingPointTy() ? Builder->CreateFCmpOEQ(va, vb) : Builder->CreateICmpEQ(va, vb);
      }
      res = Builder->CreateAnd(same, Builder->CreateOr(fa, eqv), "is");
    }
    llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
    if (dst_ty && res->getType() != dst_ty && dst_ty->isIntegerTy()) res = Builder->CreateZExtOrTrunc(res, dst_ty);
    put_result(ctx, dst_var, res);
    return true;
  }
  // issue 011: isinstance against a REAL class -- needed for
  // `except X as e:` matching against the pending-exception slot's
  // whole-program union type, which defeats FA's per-CS constant
  // folding. There's no runtime hierarchy to walk (a record's only
  // identity is its classtag pointer, compared by equality), so
  // build a compile-time disjunction over the class's implementors
  // (mirrors cg.cc's identical fix and fa.cc's OWN isinstance
  // constant-folding, which reads cs2->sym->meta_type->implementors
  // the same way) instead of falling through to the (wrong for this
  // case -- compares the OBJECT POINTER, not its classtag) generic
  // `lhs == rhs` path below.
  if (pn->prim->index == P_prim_isinstance && rhs_var->sym && rhs_var->sym != sym_nil_type &&
      rhs_var->sym->meta_type != sym_nil_type) {
    // cg.cc's identical fix: the second arg is usually ALREADY the
    // concrete class Sym (a raw sym_primitive send built directly at
    // the checking call site) -- use it as-is when it looks like a
    // real record type (type_kind Type_RECORD, has.n > 0).
    // ->meta_type is a DIFFERENT (meta-level, has.n==0) Sym whose own
    // implementors are empty here; it's only the right hop for a
    // value-vs-type-Sym split (build_isinstance_call's shared
    // isinstance() clone, where the formal itself carries no
    // concrete type_kind).
    // One class or a tuple of them (cg_isinstance_plan, pyc issues/224).
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    // The test for one class (`meta`), or for the operand's own.
    auto test = [&](Sym *meta) -> llvm::Value * {
    bool nil_test = false, guard_null = false;
    Vec<Sym *> concrete;
    int decided = cg_isinstance_plan(pn, nil_test, guard_null, concrete, meta);
    llvm::Value *res;
    if (decided >= 0) {
      res = decided ? llvm::ConstantInt::getTrue(*TheContext) : llvm::ConstantInt::getFalse(*TheContext);
    } else if (nil_test) {
      // {None, T}: an instance exactly when not None (the null pointer)
      res = lhs->getType()->isPointerTy() ? Builder->CreateIsNotNull(lhs, "isnotnone")
                                          : Builder->CreateICmpNE(lhs, llvm::ConstantInt::get(lhs->getType(), 0));
    } else if (!concrete.n) {
      res = llvm::ConstantInt::getFalse(*TheContext);
    } else {
      // A None operand has no tag word: branch around the load when the
      // operand may be None (cg.cc's `x != 0 && ...`).
      llvm::BasicBlock *entry_bb = nullptr, *load_bb = nullptr, *join_bb = nullptr;
      if (guard_null && lhs->getType()->isPointerTy()) {
        entry_bb = Builder->GetInsertBlock();
        llvm::Function *fn = entry_bb->getParent();
        load_bb = llvm::BasicBlock::Create(*TheContext, "isi.tag", fn);
        join_bb = llvm::BasicBlock::Create(*TheContext, "isi.join", fn);
        Builder->CreateCondBr(Builder->CreateIsNotNull(lhs, "isi.nn"), load_bb, join_bb);
        Builder->SetInsertPoint(load_bb);
      }
      llvm::Value *tag = Builder->CreateLoad(ptr_ty, lhs, "classtag");
      res = llvm::ConstantInt::getFalse(*TheContext);
      Vec<llvm::GlobalVariable *> tested;
      for (Sym *impl : concrete) {
        Vec<Sym *> ms;
        cg_tag_family_members(impl, ms);  // ifa/206: a split family's every tag
        for (Sym *m : ms) {
          llvm::GlobalVariable *g = get_classtag_global(m);
          if (!tested.set_add(g)) continue;
          res = Builder->CreateOr(res, Builder->CreateICmpEQ(tag, g, "isocmp"));
        }
      }
      if (join_bb) {
        llvm::BasicBlock *tag_end = Builder->GetInsertBlock();
        Builder->CreateBr(join_bb);
        Builder->SetInsertPoint(join_bb);
        llvm::PHINode *phi = Builder->CreatePHI(res->getType(), 2, "isi");
        phi->addIncoming(llvm::ConstantInt::getFalse(*TheContext), entry_bb);
        phi->addIncoming(res, tag_end);
        res = phi;
      }
    }
    return res;
    };
    Vec<Sym *> metas;
    cg_isinstance_class_arms(pn, metas);  // issues/258: one of several classes
    llvm::Value *res = metas.n ? nullptr : test(nullptr);
    for (Sym *m : metas) {
      llvm::Value *t = test(m);
      Sym *c = cg_class_value_of(m);
      llvm::Value *id = c ? (llvm::Value *)get_class_object_global(c)
                          : Builder->CreateIntToPtr(Builder->getInt64(2 * m->meta_type->id + 1), ptr_ty);
      llvm::Value *cv = value_for_var(ctx, rhs_var);
      if (!cv) codegen_fail(pn, "isinstance: the class operand has no value (issues/258)");
      if (cv->getType()->isIntegerTy()) cv = Builder->CreateIntToPtr(cv, ptr_ty);
      t = Builder->CreateAnd(Builder->CreateICmpEQ(cv, id, "iscls"), t);
      res = res ? Builder->CreateOr(res, t) : t;
    }
    llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
    if (dst_ty && res->getType() != dst_ty && dst_ty->isIntegerTy()) res = Builder->CreateZExtOrTrunc(res, dst_ty);
    put_result(ctx, dst_var, res);
    return true;
  }
  llvm::Value *rhs = nullptr;
  if (pn->prim->index == P_prim_isinstance && rhs_var->sym &&
      (rhs_var->sym == sym_nil_type || rhs_var->sym->meta_type == sym_nil_type)) {
    // issue 011: an exception-propagation check (emit_exc_check)
    // that ifa/optimize/exc_check_fold.cc proved can never fire has
    // ALREADY had its condition Var rewritten to FA's own canonical
    // true_type constant by the time codegen runs --
    // virtual_cg_is_const_folded_send's check upstream
    // (virtual_cg_emit_send) skips this whole send for that case, so
    // this function is never even reached for it; the downstream
    // Code_IF handling then elides the dead arm too. No
    // special-casing needed here -- just the ordinary null compare.
    llvm::Type *t = lhs->getType();
    if (t->isPointerTy()) {
      rhs = llvm::ConstantPointerNull::get(
          llvm::cast<llvm::PointerType>(t));
    } else {
      rhs = llvm::ConstantInt::get(t, 0);
    }
  } else {
    // pyc issues/260: a callee compared with a selector or a function.
    rhs = rhs_var->sym->is_fun ? fun_identity_token(rhs_var->sym) : symbol_token(rhs_var->sym);
    if (!rhs) rhs = value_for_var(ctx, rhs_var);
    if (!rhs) return false;
    // Coerce to lhs's type if needed.
    if (lhs->getType() != rhs->getType()) {
      if (lhs->getType()->isPointerTy() && rhs->getType()->isPointerTy()) {
        // opaque ptrs no-op.
      } else if (lhs->getType()->isPointerTy() && rhs->getType()->isIntegerTy()) {
        rhs = Builder->CreateIntToPtr(rhs, lhs->getType());
      } else if (lhs->getType()->isIntegerTy() && rhs->getType()->isPointerTy()) {
        rhs = Builder->CreatePtrToInt(rhs, lhs->getType());
      }
    }
  }
  llvm::Value *res = Builder->CreateICmpEQ(lhs, rhs,
      cg_get_string(dst_var) ? cg_get_string(dst_var) : "is");
  // Coerce to dst type (typically i1, but FA may widen).
  llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
  if (dst_ty && res->getType() != dst_ty) {
    if (dst_ty->isIntegerTy()) {
      res = Builder->CreateZExtOrTrunc(res, dst_ty);
    }
  }
  put_result(ctx, dst_var, res);
  return true;
}

// -------------------------------------------------------------
// P_prim_strcat: string concatenation via _CG_strcat(a, b).
// SEND shape: __operator + s1 s2; rvals[o]=s1, rvals[o+2]=s2.
// rvals[o+1] is the '+' operator symbol — skipped.
static bool emit_send_strcat(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_strcat) return false;
  if (pn->lvals.n < 1) return false;
  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (pn->rvals.n < o + 3) return false;
  Var *a_var = pn->rvals.v[o];
  Var *b_var = pn->rvals.v[o + 2];
  Var *dst_var = pn->lvals.v[0];
  if (!a_var || !b_var || !dst_var) return false;
  llvm::Value *a = value_for_var(ctx, a_var);
  llvm::Value *b = value_for_var(ctx, b_var);
  if (!a || !b) return false;
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Function *fn = get_runtime_helper(
      "_CG_strcat", ptr_ty, { ptr_ty, ptr_ty });
  llvm::Value *res = Builder->CreateCall(fn, { a, b },
      cg_get_string(dst_var) ? cg_get_string(dst_var) : "concat");
  put_result(ctx, dst_var, res);
  return true;
}

// -------------------------------------------------------------
// P_prim_len: length of string or list.
//   - String: i64 at (s - 8)  (_CG_string layout: {i64 len, char data[]})
//   - List:   i32 at (l - 12) (_CG_list_struct: {u32 total @-16,
//             u32 len @-12, void* ptr @-8, char data[] @0})
// issues/219: `type(x)` / `x.__class__` (see cg.cc's c_prim_typeof).
static bool emit_send_typeof(EmitCtx &ctx, PNode *pn) {
  if (pn->prim && pn->prim->index == P_prim_has_attr) return emit_has_attr(ctx, pn);  // issues/219
  if (pn->prim && pn->prim->index == P_prim_to_symbol) return true;  // a symbol: compile time only
  if (pn->prim && pn->prim->index == P_prim_issubclass) {
    if (!pn->lvals.n || !pn->lvals[0]->live) return true;
    Vec<Sym *> subs;
    cchar *why;
    int decided = cg_issubclass_plan(pn, subs, &why);
    if (why) codegen_fail(pn, "issubclass cannot be compiled: %s (issues/234)", why);
    llvm::Value *res = Builder->getInt1(decided == 1);
    if (decided < 0) {
      llvm::Value *x = value_for_var(ctx, pn->rvals[2]);
      if (!x) return true;
      for (Sym *s : subs) {
        Sym *c = cg_class_value_of(s);
        llvm::Value *k = c ? (llvm::Value *)get_class_object_global(c)
                           : llvm::ConstantExpr::getIntToPtr(Builder->getInt64(2 * s->id + 1), x->getType());
        res = Builder->CreateOr(res, Builder->CreateICmpEQ(x, k), "issubclass");
      }
    }
    llvm::Type *ty = sym_to_llvm_type(pn->lvals[0]->type);
    if (ty && ty != res->getType() && ty->isIntegerTy()) res = Builder->CreateZExtOrTrunc(res, ty);
    put_result(ctx, pn->lvals[0], res);
    return true;
  }
  if (!pn->prim || (pn->prim->index != P_prim_typeof && pn->prim->index != P_prim_class_name)) return false;
  int o = (pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  Var *x = pn->rvals[o];
  Var *r = pn->lvals.n ? pn->lvals[0] : nullptr;
  if (!r || !r->live) return true;
  bool by_tag;
  cchar *why;
  if (pn->prim->index == P_prim_class_name) {
    Sym *c = cg_class_name_plan(x, &by_tag, &why);
    if (c)
      put_result(ctx, r, materialize_pyc_string(if1->callback->class_display_name(c)));
    else if (by_tag) {
      llvm::Value *cls = value_for_var(ctx, x);
      if (!cls) return true;
      llvm::Type *ptr = llvm::PointerType::getUnqual(*TheContext);
      llvm::Value *np = Builder->CreateStructGEP(type_object_struct(), cls, 1, "namep");
      put_result(ctx, r, Builder->CreateLoad(ptr, np, "name"));
    } else
      codegen_fail(pn, "__name__ cannot be compiled: %s (issues/219)", why);
    return true;
  }
  Sym *c = cg_typeof_plan(x->type, &by_tag, &why);
  if (c) {
    put_result(ctx, r, get_class_object_global(c));
  } else if (by_tag) {
    llvm::Value *obj = value_for_var(ctx, x);
    if (!obj) return true;
    llvm::Type *ptr = llvm::PointerType::getUnqual(*TheContext);
    llvm::Value *tag = Builder->CreateLoad(ptr, obj, "classtag");
    llvm::Value *clsp = Builder->CreateStructGEP(type_object_struct(), tag, 2, "clsp");
    put_result(ctx, r, Builder->CreateLoad(ptr, clsp, "cls"));
  } else
    codegen_fail(pn, "type(x) cannot be compiled: %s (issues/219)", why);
  return true;
}

static bool emit_send_len(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_len) return false;
  if (pn->lvals.n < 1) return false;
  Var *dst_var = pn->lvals.v[0];
  if (!dst_var) return false;
  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (o >= pn->rvals.n) return false;
  Var *obj_var = pn->rvals.v[o];
  if (!obj_var || !obj_var->type) return false;
  llvm::Value *obj = value_for_var(ctx, obj_var);
  if (!obj) return false;

  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  Sym *t = obj_var->type;
  bool is_string = (t == sym_string ||
                    (sym_string && sym_string->specializers.set_in(t)) ||
                    t == sym_bytes ||
                    (sym_bytes && sym_bytes->specializers.set_in(t)));
  llvm::Value *len;
  if (is_string) {
    // String: i64 at offset -8.
    llvm::Value *off = llvm::ConstantInt::get(i64, -8);
    llvm::Value *header_ptr = Builder->CreateGEP(i8, obj, off);
    len = Builder->CreateLoad(i64, header_ptr,
        cg_get_string(dst_var) ? cg_get_string(dst_var) : "len");
  } else {
    // List: u32 `len` field at offset -12; zero-extend to i64.
    //
    // ifa/166: NULL is a legal `_CG_list` and means EMPTY. The C
    // backend has always said so -- `_CG_prim_len` is
    // `((_l) ? _CG_list_len(_l) : 0)` -- and pyc produces one routinely:
    // `_CG_list_mult_internal` returns 0 for a zero repeat count
    // (`[1] * 0`), and GC_MALLOC zeroing leaves a never-assigned list
    // field NULL. This path loaded the header unconditionally, so
    //
    //   a = [1] * 0
    //   print(len(a))
    //
    // segfaulted under -b while the C backend printed 0. Guard the load
    // the way the C macro does, and let the optimiser fold it away
    // wherever the pointer is known non-null.
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Function *fn = Builder->GetInsertBlock()->getParent();
    llvm::Value *is_null = Builder->CreateIsNull(obj, "list_is_null");
    llvm::BasicBlock *load_bb = llvm::BasicBlock::Create(*TheContext, "len.load", fn);
    llvm::BasicBlock *cont_bb = llvm::BasicBlock::Create(*TheContext, "len.cont", fn);
    llvm::BasicBlock *entry_bb = Builder->GetInsertBlock();
    Builder->CreateCondBr(is_null, cont_bb, load_bb);
    Builder->SetInsertPoint(load_bb);
    llvm::Value *off = llvm::ConstantInt::get(i64, -12);
    llvm::Value *len_addr = Builder->CreateGEP(i8, obj, off, "len_addr");
    llvm::Value *len32 = Builder->CreateLoad(i32, len_addr, "len32");
    llvm::Value *len_loaded = Builder->CreateZExt(len32, i64, "len");
    Builder->CreateBr(cont_bb);
    Builder->SetInsertPoint(cont_bb);
    llvm::PHINode *phi = Builder->CreatePHI(i64, 2, "len");
    phi->addIncoming(llvm::ConstantInt::get(i64, 0), entry_bb);
    phi->addIncoming(len_loaded, load_bb);
    len = phi;
  }
  // Coerce to dst type.
  llvm::Type *dst_ty = sym_to_llvm_type(dst_var->type);
  if (dst_ty && len->getType() != dst_ty) {
    if (dst_ty->isIntegerTy()) {
      len = Builder->CreateZExtOrTrunc(len, dst_ty);
    }
  }
  put_result(ctx, dst_var, len);
  return true;
}

// Method-pointer slots of a new object (cg.cc's c_install_method_slots;
// ifa/issues/029, 030).
static void llvm_install_method_slots(EmitCtx &ctx, Sym *dt, llvm::StructType *st, llvm::Value *obj) {
  Vec<PolymorphicSlot> *pslots = cg_new_to_val_map.get(ctx.fn);
  if (!pslots) return;
  for (PolymorphicSlot &ps : *pslots) {
    if (ps.classes && !ps.classes->set_in(dt)) continue;
    if (!cg_field_live(dt, ps.slot) || !ps.fun_val->cg_string) continue;
    llvm::Function *fv = TheModule->getFunction(ps.fun_val->cg_string);
    if (fv) Builder->CreateStore(fv, Builder->CreateStructGEP(st, obj, llvm_fld(dt, ps.slot)));
  }
}

// -------------------------------------------------------------
// P_prim_clone / P_prim_clone_vector: copy a prototype struct.
//   clone: GC_malloc(dst_size) + memcpy(src, min(dst,src) bytes).
//     dst_size may exceed src_size for subclass destinations.
//   clone_vector: _CG_prim_clone_vector_runtime(proto, sz, n_extra).
static bool emit_send_clone(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  if (pn->prim->index != P_prim_clone &&
      pn->prim->index != P_prim_clone_vector &&
      pn->prim->index != P_prim_copy) return false;
  if (pn->lvals.n < 1) return false;
  Var *dst_var = pn->lvals.v[0];
  if (!dst_var || !dst_var->type) return false;

  llvm::Type *ret_ty = sym_to_llvm_type(dst_var->type);
  if (!ret_ty) ret_ty = llvm::PointerType::getUnqual(*TheContext);

  int o = (pn->rvals.n > 0 && pn->rvals.v[0] &&
           pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
  if (o >= pn->rvals.n) return false;
  Var *src_var = pn->rvals.v[o];
  if (!src_var || !src_var->type) return false;
  llvm::Value *src = value_for_var(ctx, src_var);
  if (!src) return false;

  // Scalar (or string) copy is identity — no struct to clone.
  // Mirrors cg.cc's P_prim_copy Type_RECORD check; reachable via
  // deepcopy's monomorphic int64 leaf contour (pyc issues/025 R1
  // item 5).
  if (pn->prim->index == P_prim_copy && dst_var->type->type_kind != Type_RECORD) {
    put_result(ctx, dst_var, src);
    return true;
  }

  // A copy whose SOURCE is not one record type -- a union of same-class
  // CreationSets, original and copies (issues/029) -- has no compile-time
  // size. Copy the allocation's run-time size, as cg.cc does
  // (`_CG_prim_copy_any`). Sizing it from the union's struct copied 16 of
  // TreeNode's 168 bytes in genetic2's __deepcopy__ and left its method
  // slots NULL, so `__str__` on a copied genome called address 0.
  if (pn->prim->index == P_prim_copy &&
      (!src_var->type || src_var->type->type_kind != Type_RECORD)) {
    llvm::Type *ptr_ty0 = llvm::PointerType::getUnqual(*TheContext);
    llvm::Type *i64t = llvm::Type::getInt64Ty(*TheContext);
    llvm::StructType *ds = sym_to_llvm_struct(dst_var->type);
    const uint64_t ds_sz = ds && ds->isSized() ? (uint64_t)TheModule->getDataLayout().getTypeAllocSize(ds) : 0;
    llvm::Function *fn = get_runtime_helper("_CG_prim_copy_any", ptr_ty0, { ptr_ty0, i64t });
    llvm::Value *res = Builder->CreateCall(fn, { src, llvm::ConstantInt::get(i64t, ds_sz) },
                                           cg_get_string(dst_var) ? cg_get_string(dst_var) : "copy");
    // pyc issues/226: the copy is of its own version, not the source's (cg.cc).
    if (ds_sz && cg_tag_is_concrete(dst_var->type))
      Builder->CreateStore(get_classtag_global(dst_var->type), Builder->CreateStructGEP(ds, res, 0));
    if (ds_sz) llvm_install_method_slots(ctx, dst_var->type, ds, res);
    put_result(ctx, dst_var, res);
    return true;
  }
  // Compute size of dst's underlying struct.
  llvm::StructType *dst_struct =
      sym_to_llvm_struct(dst_var->type);
  llvm::StructType *src_struct =
      sym_to_llvm_struct(src_var->type);
  if (!dst_struct && src_struct) dst_struct = src_struct;
  if (!dst_struct) return false;
  if (!src_struct) src_struct = dst_struct;
  const llvm::DataLayout &DL = TheModule->getDataLayout();
  if (!dst_struct->isSized() || !src_struct->isSized()) return false;
  uint64_t dst_sz = DL.getTypeAllocSize(dst_struct);
  uint64_t src_sz = DL.getTypeAllocSize(src_struct);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);

  if (pn->prim->index == P_prim_clone || pn->prim->index == P_prim_copy) {
    // Plain clone: GC_malloc(dst_size) + memcpy from src.
    // The materialized emit uses this approach (no runtime
    // call — the `_CG_prim_clone_dst` macro is static inline
    // in pyc_c_runtime.h, not linkable).
    llvm::Value *new_p = cg_alloc(llvm::ConstantInt::get(i64, dst_sz), IFA_ALLOC_CLONE,
        cg_get_string(dst_var) ? cg_get_string(dst_var) : "clone");
    // memcpy(new_p, src, min(dst_size, src_size)).
    uint64_t copy_sz = dst_sz < src_sz ? dst_sz : src_sz;
#if LLVM_VERSION_MAJOR >= 19
    llvm::Function *memcpy_fn = llvm::Intrinsic::getOrInsertDeclaration(
        TheModule.get(), llvm::Intrinsic::memcpy,
        { ptr_ty, ptr_ty, i64 });
#else
    llvm::Function *memcpy_fn = llvm::Intrinsic::getDeclaration(
        TheModule.get(), llvm::Intrinsic::memcpy,
        { ptr_ty, ptr_ty, i64 });
#endif
    Builder->CreateCall(memcpy_fn,
        { new_p, src, llvm::ConstantInt::get(i64, copy_sz),
          llvm::ConstantInt::getFalse(*TheContext) });
    // ifa/206 step 2: a type with its own tag is re-stamped; the copy
    // carried the source's.
    if (cg_tag_is_concrete(dst_var->type))
      Builder->CreateStore(get_classtag_global(dst_var->type), Builder->CreateStructGEP(dst_struct, new_p, 0));
    // issues/219: the clone copies only the prototype's own layout, which
    // may not hold these fields at all (cg.cc's c_unset_stamp).
    if (pn->prim->index == P_prim_clone) llvm_unset_stamp(dst_var->type, dst_struct, new_p);
    // issues/196: a member the copied bytes cannot be read as through the
    // destination's layout is stored again, converted from the source's
    // own (cg.cc's c_copy_reconvert).
    {
      Vec<int> slots;
      if (src_struct != dst_struct || src_var->type != dst_var->type)
        cg_copy_reconvert_slots(src_var->type, dst_var->type, slots);
      for (int i : slots) {
        int si = llvm_fld(src_var->type, i), di = llvm_fld(dst_var->type, i);
        if (si >= (int)src_struct->getNumElements() || di >= (int)dst_struct->getNumElements()) continue;
        llvm::Value *v = Builder->CreateLoad(src_struct->getElementType(si), Builder->CreateStructGEP(src_struct, src, si));
        v = slot_store_cast(v, dst_struct->getElementType(di));
        Builder->CreateStore(v, Builder->CreateStructGEP(dst_struct, new_p, di));
      }
    }
    llvm_install_method_slots(ctx, dst_var->type, dst_struct, new_p);
    put_result(ctx, dst_var, new_p);
    return true;
  }

  // Vector form: cg.cc:444 emits `_CG_prim_clone_vector(c, v)`
  // which expands to `_CG_prim_primitive_clone_vector(c,
  // sizeof(*(c)), v)` — the same symbol exported from
  // libpyc_runtime.a via extern inline in pyc_runtime.c.
  if (pn->rvals.n <= o + 1) return false;
  llvm::Value *v_extra = value_for_var(ctx, pn->rvals.v[o + 1]);
  if (!v_extra) return false;
  // Coerce v_extra to i64 if needed.
  if (v_extra->getType()->isIntegerTy() &&
      !v_extra->getType()->isIntegerTy(64)) {
    v_extra = Builder->CreateZExtOrTrunc(v_extra, i64);
  }
  llvm::Function *fn = get_runtime_helper(
      "_CG_prim_primitive_clone_vector", ptr_ty,
      { ptr_ty, i64, i64 });
  llvm::Value *res = Builder->CreateCall(
      fn, { src, llvm::ConstantInt::get(i64, src_sz), v_extra },
      cg_get_string(dst_var) ? cg_get_string(dst_var) : "clone_v");
  put_result(ctx, dst_var, res);
  return true;
}

// -------------------------------------------------------------
// P_prim_new: class instantiation — GC_malloc(sizeof(struct)).
// Without this, class-prototype globals stay null and attribute
// stores on class instances crash at runtime.
static bool emit_send_new(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_new) return false;
  if (pn->lvals.n < 1) return false;
  Var *dst_var = pn->lvals.v[0];
  if (!dst_var || !dst_var->type) return false;

  // dst's type is typically Type_RECORD with the struct as
  // the element of a ptr wrapper.  Find the underlying struct
  // for sizeof.
  Sym *t_sym = dst_var->type;
  llvm::StructType *struct_ty = nullptr;
  if (t_sym->type_kind == Type_RECORD) {
    struct_ty = sym_to_llvm_struct(t_sym);
  } else if (t_sym->element) {
    // Fallback: maybe type is wrapped in something else.
    struct_ty = sym_to_llvm_struct(t_sym->element->type);
  }
  if (!struct_ty) return false;
  const llvm::DataLayout &DL = TheModule->getDataLayout();
  if (!struct_ty->isSized()) return false;
  uint64_t sz = DL.getTypeAllocSize(struct_ty);

  llvm::Value *sz_v = llvm::ConstantInt::get(
      llvm::Type::getInt64Ty(*TheContext), sz);
  // An object made straight into a global lives as long as the program.
  llvm::Value *result = cg_alloc(sz_v, g_var_to_global.get(dst_var) ? IFA_ALLOC_GLOBAL : IFA_ALLOC_RECORD,
      cg_get_string(dst_var) ? cg_get_string(dst_var) : "new");
  // ifa/issues/030: stamp the classtag into the prototype; every
  // instance inherits it via emit_send_clone's memcpy.
  if (cg_has_classtag(t_sym)) {
    llvm::Value *tag_gep = Builder->CreateStructGEP(struct_ty, result, 0);
    Builder->CreateStore(get_classtag_global(t_sym), tag_gep);
  }
  llvm_unset_stamp(t_sym, struct_ty, result);  // issues/219
  put_result(ctx, dst_var, result);
  return true;
}

// -------------------------------------------------------------
// P_prim_make: tuple and list literals.
//
// The C backend uses _CG_prim_tuple(<type>, n) with a C
// preprocessor sizeof; at LLVM level we call the runtime's
// _CG_prim_tuple_list_internal(size, n) with a DataLayout size.
//
// Three sub-shapes:
//   1. Tuple (rvals[2]->sym in sym_tuple->specializers):
//      _CG_prim_tuple_list_internal(sizeof(struct), n) → dst,
//      then per-field GEP+Store for rvals[3..].
//   2. Struct-shape list (lvals[0]->type is Type_RECORD):
//      same as tuple path — same helper, same field stores.
//   3. Flat list (sym_list specializer, type NOT Type_RECORD):
//      _CG_prim_tuple_list_internal(sizeof(elem), n) → dst,
//      then per-index GEP+Store for rvals[3..].

// issues/110 / ifa/issues/090: make_seq -- a container of `kind` with
// no fixed arity, copied from `src`. The C backend emits
//
//   dst = (_CG_list)_CG_list_getslice(src, sizeof(elem), 0, len(src), 1)
//
// and the LLVM backend had no case at all, so the shared dispatcher
// fell through to the generic `_CG_prim_<name>` external and the link
// failed with an undefined `_CG_prim_make_seq`. That was invisible
// while make_seq was only reachable behind PYC_MAKESEQ; making
// tuple.__add__ use it put the prim in EVERY program.
//
// A full slice with the sentinel bounds is the copy -- _CG_list_getslice
// clamps them to the list, which is exactly how `[:]` is already
// emitted -- so no separate length read is needed here.
static bool emit_send_make_seq(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim || pn->prim->index != P_prim_make_seq) return false;
  if (pn->lvals.n < 1 || pn->rvals.n < 4) return false;
  Var *dst_var = pn->lvals.v[0];
  if (!dst_var || !dst_var->type) return false;
  llvm::Value *src = value_for_var(ctx, pn->rvals.v[3]);
  if (!src) return false;

  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  const llvm::DataLayout &DL = TheModule->getDataLayout();

  uint64_t esz = 8;
  Sym *dt = dst_var->type;
  if (dt && dt->element && dt->element->type) {
    llvm::Type *et = sym_to_llvm_type(dt->element->type);
    if (et && et->isSized()) esz = DL.getTypeAllocSize(et);
  }

  llvm::FunctionType *gs_ty = llvm::FunctionType::get(ptr_ty, {ptr_ty, i64, i64, i64, i64}, false);
  llvm::Function *gs = TheModule->getFunction("_CG_list_getslice");
  if (!gs)
    gs = llvm::Function::Create(gs_ty, llvm::Function::ExternalLinkage, "_CG_list_getslice", TheModule.get());
  llvm::Value *res = Builder->CreateCall(gs, {src, llvm::ConstantInt::get(i64, esz),
                                              llvm::ConstantInt::get(i64, INT32_MIN),
                                              llvm::ConstantInt::get(i64, INT32_MAX),
                                              llvm::ConstantInt::get(i64, 1)});
  // ifa/102: a make_seq tuple has no static arity, and says so in its
  // header (pyc_c_runtime.h _CG_TUPLE_DYNAMIC).
  if (pn->rvals.v[2] && sym_tuple->specializers.set_in(pn->rvals.v[2]->sym)) {
    llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Value *addr = Builder->CreateGEP(i8, res, llvm::ConstantInt::get(i64, -16), "total_addr");
    llvm::Value *tot = Builder->CreateLoad(i32, addr, "total");
    Builder->CreateStore(Builder->CreateOr(tot, llvm::ConstantInt::get(i32, 0x40000000u)), addr);
  }
  put_result(ctx, dst_var, res);
  return true;
}

// ifa/185: the fixed-arity bit of a tuple header, the high bit of its u32
// total_len at obj-16 (pyc_c_runtime.h _CG_TUPLE_FIXED_ARITY).
static llvm::Value *tuple_total_len_addr(llvm::Value *obj) {
  llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  return Builder->CreateGEP(i8, obj, llvm::ConstantInt::get(i64, -16), "total_addr");
}
static void emit_tuple_set_fixed(llvm::Value *obj) {
  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Value *addr = tuple_total_len_addr(obj);
  llvm::Value *tot = Builder->CreateLoad(i32, addr, "total");
  Builder->CreateStore(Builder->CreateOr(tot, llvm::ConstantInt::get(i32, 0x80000000u)), addr);
}
static llvm::Value *emit_tuple_is_fixed(llvm::Value *obj) {
  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Value *tot = Builder->CreateLoad(i32, tuple_total_len_addr(obj), "total");
  return Builder->CreateICmpNE(Builder->CreateAnd(tot, llvm::ConstantInt::get(i32, 0x80000000u)),
                               llvm::ConstantInt::get(i32, 0), "fixed");
}
// ifa/102: the layout dispatch's header tests. `mask` is the bits read,
// `want` what they must equal: fixed 0x80000000, dynamic 0x40000000, or a
// plain list, neither.
static llvm::Value *emit_tuple_bits_are(llvm::Value *obj, uint32_t mask, uint32_t want) {
  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Value *tot = Builder->CreateLoad(i32, tuple_total_len_addr(obj), "total");
  return Builder->CreateICmpEQ(Builder->CreateAnd(tot, llvm::ConstantInt::get(i32, mask)),
                               llvm::ConstantInt::get(i32, want), "layout");
}

bool emit_send_make(EmitCtx &ctx, PNode *pn) {
  if (!pn || !pn->prim) return false;
  if (pn->prim->index == P_prim_make_seq) return emit_send_make_seq(ctx, pn);
  if (pn->prim->index != P_prim_make) return false;
  if (pn->lvals.n < 1 || pn->rvals.n < 3) return false;
  if (!pn->rvals.v[2] || !pn->rvals.v[2]->sym) return false;

  Var *dst_var = pn->lvals.v[0];
  // issues/227: a closure of given parts (cg.cc's P_prim_make). Unused, it
  // has no type.
  if (cg_make_kind(pn) == sym_closure) {
    Sym *ct = dst_var && dst_var->live ? closure_fun_type(dst_var) : nullptr;
    if (!ct) return true;
    llvm::StructType *st = sym_to_llvm_struct(ct);
    if (!st || !st->isSized()) return false;
    uint64_t sz = TheModule->getDataLayout().getTypeAllocSize(st);
    llvm::Value *res = cg_alloc(llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), sz), IFA_ALLOC_PARTIAL,
                                cg_get_string(dst_var) ? cg_get_string(dst_var) : "closure");
    put_result(ctx, dst_var, res);
    for (unsigned i = 3; i < (unsigned)pn->rvals.n && i - 3 < st->getNumElements(); i++) {
      llvm::Value *part = pn->rvals.v[i] ? value_for_var(ctx, pn->rvals.v[i]) : nullptr;
      if (!part) continue;
      Builder->CreateStore(coerce_slot_value(part, st->getElementType(i - 3)), Builder->CreateStructGEP(st, res, i - 3));
    }
    return true;
  }
  if (!dst_var || !dst_var->type) return false;

  Sym *target = cg_make_kind(pn);  // issues/220: or the class `cls` names
  bool is_tuple = sym_tuple && sym_tuple->specializers.set_in(target);
  bool is_list_or_vec =
      (sym_list && sym_list->specializers.set_in(target)) ||
      target->is_vector;

  if (!is_tuple && !is_list_or_vec) return false;

  // Decide shape.  Type_RECORD lvals[0]->type means the list
  // is being held by struct (mixed-type tuple-list); else flat.
  Sym *dst_ty = dst_var->type;
  bool is_struct_shape =
      is_tuple ||
      (is_list_or_vec && dst_ty->type_kind == Type_RECORD);

  int n_elements = pn->rvals.n - 3;

  llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
  llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  const llvm::DataLayout &DL = TheModule->getDataLayout();

  if (is_struct_shape) {
    // Stage 1: allocate via `_CG_prim_tuple_list_internal`.
    // Element type for the helper's size arg is the struct
    // itself (sizeof entire record, like cg.cc's
    // `_CG_prim_tuple(<type>, n)`).
    llvm::StructType *struct_ty = sym_to_llvm_struct(dst_ty);
    if (!struct_ty || !struct_ty->isSized()) return false;
    uint64_t sz_bytes = DL.getTypeAllocSize(struct_ty);
    llvm::Value *size_arg = llvm::ConstantInt::get(i32, sz_bytes);
    // pyc convention: n+1 for over-allocation when the lvals[0]
    // is a Type_RECORD-shaped list; tuples don't need the +1
    // semantically but cg.cc emits rvals.n - 2 in both cases,
    // which IS n+1 (n_elements + 1 marker).  Match the C
    // backend exactly.
    int alloc_count = pn->rvals.n - 2;
    llvm::Value *n_arg = llvm::ConstantInt::get(i32, alloc_count);
    llvm::Function *helper = get_runtime_helper(
        "_CG_prim_tuple_list_internal", ptr_ty, { i32, i32 });
    llvm::Value *alloc =
        Builder->CreateCall(helper, { size_arg, n_arg },
                             cg_get_string(dst_var)
                                 ? cg_get_string(dst_var) : "tmp");
    put_result(ctx, dst_var, alloc);

    // Per-field FIELD_STORE.  GEP into the struct slots
    // and CreateStore each rval.
    int n_fields = struct_ty->getNumElements();
    for (int i = 3; i < pn->rvals.n; i++) {
      int field_idx = i - 3;
      if (field_idx >= n_fields) break;
      if (!llvm_member_exists(dst_ty, field_idx)) continue;  // ifa/201: no such member to store
      Var *val_var = pn->rvals.v[i];
      if (!val_var) continue;
      llvm::Value *val = value_for_var(ctx, val_var);
      if (!val) continue;
      llvm::Value *gep = Builder->CreateStructGEP(
          struct_ty, alloc, field_idx);
      if (llvm::Value *a = nil_scalar_adapt(val, struct_ty->getElementType(field_idx))) val = a;  // issues/048
      Builder->CreateStore(val, gep);
    }

    // Stage 2 conversion to runtime list shape — also needed
    // for plain tuples now (issues/025 plcfrs), not just the
    // list-struct case: a real, fixed-arity tuple was left
    // with Stage 1's over-allocated `alloc_count` (n+1) baked
    // into its list-header length instead of the true element
    // count. Harmless as long as every consumer resolves the
    // tuple's arity at compile time (constant-field access
    // always does), but tuples of *differing* arity unioned
    // together (e.g. grammar rules with a variable RHS length)
    // push len()/non-constant indexing onto the runtime
    // fallback, which reads that wrong length directly --
    // confirmed: a phantom trailing element, the exact
    // issues/044 symptom, that fix never reached this path.
    // Mirrors cg_normalize_v2's `_CG_to_list_runtime` lowering.
    // cg.cc skips this because at C level the runtime macro
    // handles the conversion inline (see its own P_prim_make
    // case, same commit); at LLVM level we need an explicit
    // helper call.
    if (is_list_or_vec || is_tuple) {
      llvm::Value *size2 = llvm::ConstantInt::get(i32, sz_bytes);
      llvm::Value *n_semantic =
          llvm::ConstantInt::get(i32, n_elements);
      llvm::Function *conv = get_runtime_helper(
          "_CG_to_list_runtime", ptr_ty,
          { ptr_ty, i32, i32 });
      llvm::Value *final = Builder->CreateCall(
          conv, { alloc, size2, n_semantic },
          cg_get_string(dst_var) ? cg_get_string(dst_var) : "dst");
      // ifa/185: a fixed-arity tuple says so in its header.
      if (is_tuple && cg_tuple_type_fixed_arity(dst_ty)) emit_tuple_set_fixed(final);
      put_result(ctx, dst_var, final);
    }
    return true;
  }

  // Flat-list path.  Allocate via `_CG_prim_list_internal`
  // (the sized variant of cg.cc's `_CG_prim_list(<elem>, n)`).
  // Element type comes from dst's CGv2Type element if
  // available; else int64 (matches the materialized fallback
  // in lower_send_alloc).
  Sym *elem_sym = nullptr;
  if (dst_ty && dst_ty->element) elem_sym = dst_ty->element->type;
  llvm::Type *elem_ty = elem_sym ? sym_to_llvm_type(elem_sym) : i64;
  if (!elem_ty || elem_ty->isVoidTy() || !elem_ty->isSized()) elem_ty = i64;
  uint64_t elem_sz = DL.getTypeAllocSize(elem_ty);
  llvm::Value *size_arg = llvm::ConstantInt::get(i32, elem_sz);
  llvm::Value *n_arg = llvm::ConstantInt::get(i32, n_elements);
  llvm::Function *helper = get_runtime_helper(
      "_CG_prim_tuple_list_internal", ptr_ty, { i32, i32 });
  llvm::Value *alloc =
      Builder->CreateCall(helper, { size_arg, n_arg },
                           cg_get_string(dst_var)
                               ? cg_get_string(dst_var) : "list");
  put_result(ctx, dst_var, alloc);

  // Per-index INDEX_STORE: GEP into the typed pointer's
  // element stride and store each rval.
  for (int i = 3; i < pn->rvals.n; i++) {
    Var *val_var = pn->rvals.v[i];
    if (!val_var) continue;
    llvm::Value *val = value_for_var(ctx, val_var);
    if (!val) continue;
    llvm::Value *idx = llvm::ConstantInt::get(i64, i - 3);
    llvm::Value *gep = Builder->CreateGEP(elem_ty, alloc, idx);
    if (llvm::Value *a = nil_scalar_adapt(val, elem_ty)) val = a;  // issues/048
    Builder->CreateStore(val, gep);
  }
  return true;
}

// -------------------------------------------------------------
// is_const_folded_send moved to codegen_common.cc
// -------------------------------------------------------------

// -------------------------------------------------------------
// Code_MOVE emit.  Port of cg.cc:simple_move (line 537) at LLVM
// level — but in SSA form an LLVM "move" is just binding the
// rhs's value to the lhs in `ctx.var_map`.  No actual store/
// load unless the lhs needs an alloca (phi destination), which
// the materialized emitter handles via its alloca pre-pass.
// For R.1.3 we skip the alloca path — relying on SSA binding
// alone may miss phi-typed locals but covers the dominant case
// and matches what cg.cc emits at the C-source level (`a = b`
// is structurally just an alias when downstream reads).
// -------------------------------------------------------------

void emit_move(EmitCtx &ctx, PNode *pn) {
  if (!pn) return;
  int n = pn->lvals.n < pn->rvals.n ? pn->lvals.n : pn->rvals.n;
  for (int i = 0; i < n; i++) {
    Var *lhs = pn->lvals.v[i];
    Var *rhs = pn->rvals.v[i];
    if (!lhs || !rhs) continue;
    if (!lhs->live) continue;
    if (lhs->sym && lhs->sym->type_kind) continue;
    // A class used as a value moves like any other (issues/219, 270).
    if (rhs->sym && rhs->sym->type_kind && !cg_class_value_of(rhs->sym) && !cg_builtin_class_id(rhs)) continue;
    if (rhs->type == sym_void || lhs->type == sym_void) continue;
    if (get_constant(lhs)) continue;
    // Alloca consolidation is handled exclusively by
    // discover_phi_targets's union-find pre-pass.  Doing
    // it at emit time would pollute alloca_map with
    // non-allocable Vars (constants, function refs) which
    // then load-from-uninitialized-slot instead of being
    // materialized.
    llvm::Value *src = value_for_var(ctx, rhs);
    // Function value moved into a variable (issues/007 split
    // identity: `public_name = internal_fn`, or `f = g` for a
    // def'd g): materialize the function's address, matching the
    // C backend's representation and the value-identity dispatch
    // comparisons. Deliberately done HERE and not in
    // value_for_var: other fn-Sym reads (e.g. builtin-class
    // prototype attribute stores) historically no-op on null, and
    // materializing addresses there pollutes vector prototypes.
    if (!src && rhs->sym && rhs->sym->is_fun && rhs->sym->fun && rhs->sym->fun->cg_string)
      src = TheModule->getFunction(rhs->sym->fun->cg_string);
    if (!src) continue;
    // Global Var as lhs: emit a real store to the
    // module-level GlobalVariable.  Without this, stores
    // like `g = expr` are dropped and subsequent loads
    // return null.
    if (llvm::GlobalVariable *gv = g_var_to_global.get(lhs)) {
      src = slot_store_cast(src, sym_to_llvm_type(lhs->type));
      Builder->CreateStore(src, gv);
    }
    put_result(ctx, lhs, src);
  }
}

// emit_send_call is defined after LLVMEmitter (which calls it).
void emit_send_call(EmitCtx &ctx, PNode *pn);
void emit_none_check(EmitCtx &ctx, Var *recv, cchar *sel);

// Code_SEND dispatcher — wraps virtual_cg_emit_send with LLVMEmitter.
// P_prim_reply is short-circuited in virtual_cg_emit_send before
// reaching any emitter hook; constant-folded SENDs are also skipped there.

// -------------------------------------------------------------
// P_prim_primitive: name-based runtime dispatch.
// rvals[1]->sym->name (or ->constant) is the primitive name.
// Default: call _CG_<name>(args).
// Special: __pyc_c_call__(ret_type, fn_name, (type, arg)*) for FFI.
// -------------------------------------------------------------

static EmitCtx *g_active_emit_ctx = nullptr;

bool emit_send_primitive(EmitCtx &ctx, PNode *pn) {
  struct Args {
    Args() { external_call_args = true; }
    ~Args() { external_call_args = false; }
  } args_scope;
  if (!pn || !pn->prim || pn->prim->index != P_prim_primitive) return false;
  if (pn->rvals.n < 2 || !pn->rvals.v[1] || !pn->rvals.v[1]->sym) return false;

  cchar *name = pn->rvals.v[1]->sym->name;
  if (!name) name = pn->rvals.v[1]->sym->constant;
  if (!name) return false;

  if (RegisteredPrim *rp = prim_get(name); rp && rp->llvm_cgfn) {
    EmitCtx *saved = g_active_emit_ctx;
    g_active_emit_ctx = &ctx;
    rp->llvm_cgfn(pn, ctx.fn);
    g_active_emit_ctx = saved;
    return true;
  }

  // __pyc_c_call__(ret_type, fn_name_const, (arg_type, arg_value)*)
  // rvals layout:
  //   [0] sym_primitive marker
  //   [1] "__pyc_c_call__" name
  //   [2] ret type sym
  //   [3] fn_name as constant-string Sym
  //   [4,5] (arg_type, arg_value) — args at odd positions
  if (strcmp(name, "__pyc_c_call__") == 0) {
    if (pn->rvals.n < 4) return false;
    Var *name_var = pn->rvals.v[3];
    if (!name_var || !name_var->sym || !name_var->sym->constant)
      return false;
    cchar *fn_name = name_var->sym->constant;
    // A leading "::" (e.g. "::exit") is a C++ global-scope qualifier for
    // the C backend's generated C++ output (so it reaches the real libc
    // symbol rather than any shadowing name) -- meaningless as an LLVM/C
    // symbol name. Without stripping it, the LLVM backend declares and
    // calls a function literally named "::exit", which never links
    // against the real `exit` (issues/013 found this via `exit()`,
    // called from the frontend's new assert-fail lowering).
    if (fn_name[0] == ':' && fn_name[1] == ':') fn_name += 2;

    // ifa/issues/096: parity with python_ifa_main.cc's c_call_codegen
    // (C backend) guard. Below, `param_tys` is built from each ARG's
    // own actual LLVM type (get_runtime_helper declares the extern
    // to match), not from __pyc_c_call__'s declared types -- and with
    // opaque pointers, a salvage-degraded `_CG_any` and a real `str`
    // are both just `ptr` at the LLVM type level, so this wouldn't
    // even fail to compile like the C backend's mismatched-pointer-
    // type error would; it would link and run, handing the target
    // function (e.g. `_CG_fopen`) a garbage/wrongly-typed value.
    // Reuses c_call_arg_type_mismatch (ifa/if1/sym.{h,cc}) so the two
    // false-positive fixes 077 found the hard way (Type_ALIAS declared
    // types, numeric width/precision tolerance) aren't re-derived here.
    // Same target whitelist as the C backend, duplicated rather than
    // shared across the two files -- matches how this primitive's
    // core logic is already kept in sync rather than shared elsewhere
    // in this function (see __pyc_format_string__ below). A mismatch is
    // refused in every mode, as in the C backend (ifa/102).
    static cchar *checked_c_call_targets[] = {
        "_CG_str_eq",  "_CG_str_ne", "_CG_str_lt", "_CG_str_le",
        "_CG_str_gt",  "_CG_str_ge", "_CG_fopen",  "_CG_chr",
        "_CG_ord",     "_CG_str_to_int64_base", "_CG_strcat", 0,
    };
    bool checked_target = false;
    for (int ti = 0; checked_c_call_targets[ti]; ti++) {
      if (!strcmp(fn_name, checked_c_call_targets[ti])) {
        checked_target = true;
        break;
      }
    }
    if (checked_target) {
      for (int i = 5; i < pn->rvals.n; i += 2) {
        Var *tv = pn->rvals.v[i - 1];
        Var *av = pn->rvals.v[i];
        if (!tv || !av) continue;
        if (c_call_arg_type_mismatch(tv->sym, av->type)) {
          codegen_fail(pn, "call argument type mismatch calling '%s' (ifa/102)", fn_name);
        }
      }
    }

    llvm::Type *ret_ty = llvm::Type::getVoidTy(*TheContext);
    if (pn->lvals.n > 0 && pn->lvals.v[0] && pn->lvals.v[0]->type) {
      ret_ty = sym_to_llvm_type(pn->lvals.v[0]->type);
      if (!ret_ty) ret_ty = llvm::Type::getVoidTy(*TheContext);
    }

    std::vector<llvm::Type *> param_tys;
    std::vector<llvm::Value *> args;
    for (int i = 5; i < pn->rvals.n; i += 2) {
      Var *v = pn->rvals.v[i];
      if (!v) continue;
      llvm::Value *val = value_for_var(ctx, v);
      if (!val) return false;
      // Convert a NUMERIC argument to the declared NUMERIC type, as the C
      // backend's prototype does implicitly. The extern is declared from
      // each argument's own type, so `math.sqrt(4)` declared `sqrt(i64)`
      // and handed libm the integer's bits as a double: 2.2e-162, silently
      // (and math.pow(2, 10) gave 1.0). Only numeric -> numeric: declared
      // types are sometimes placeholders a C macro reinterprets (`int, l`
      // for a whole list in list.__add__), and pointers pass unchanged.
      Var *tv = pn->rvals.v[i - 1];
      Sym *decl = (tv && tv->sym) ? unalias_type(tv->sym) : nullptr;
      if (decl && decl->num_kind && (val->getType()->isIntegerTy() || val->getType()->isFloatingPointTy())) {
        llvm::Type *want = sym_to_llvm_type(decl);
        if (want && want != val->getType() && (want->isIntegerTy() || want->isFloatingPointTy())) {
          llvm::Type *have = val->getType();
          if (have->isIntegerTy() && want->isFloatingPointTy())
            val = have->isIntegerTy(1) ? Builder->CreateUIToFP(val, want) : Builder->CreateSIToFP(val, want);
          else if (have->isFloatingPointTy() && want->isIntegerTy())
            val = Builder->CreateFPToSI(val, want);
          else if (have->isIntegerTy() && want->isIntegerTy())
            val = have->isIntegerTy(1) ? Builder->CreateZExtOrTrunc(val, want) : Builder->CreateSExtOrTrunc(val, want);
          else if (have->isFloatingPointTy() && want->isFloatingPointTy())
            val = Builder->CreateFPCast(val, want);
        }
      }
      args.push_back(val);
      param_tys.push_back(val->getType());
    }
    if (strcmp(fn_name, "__pyc_net_wait_read__") == 0 || strcmp(fn_name, "__pyc_net_wait_write__") == 0) {
      if (args.size() < 1) return false;
      llvm::Value *fd = args[0];
      
      llvm::Type *void_ty = llvm::Type::getVoidTy(*TheContext);
      std::vector<llvm::Type*> io_tys = {
        llvm::PointerType::getUnqual(*TheContext),
        fd->getType(),
        llvm::Type::getInt32Ty(*TheContext)
      };
      llvm::Function *reg_fn = get_runtime_helper("_CG_event_loop_register_io", void_ty, io_tys);
      
      int event = (strcmp(fn_name, "__pyc_net_wait_read__") == 0) ? 1 : 4;
      Builder->CreateCall(reg_fn, {ctx.coro_hdl, fd, Builder->getInt32(event)});

      llvm::Function *save_fn = get_intrinsic_decl(llvm::Intrinsic::coro_save);
        llvm::Value *save_res = Builder->CreateCall(save_fn, {ctx.coro_hdl});
        llvm::Function *suspend_fn = get_intrinsic_decl(llvm::Intrinsic::coro_suspend);
        llvm::Value *suspend_res = Builder->CreateCall(suspend_fn, {save_res, Builder->getFalse()});

      ensure_coro_suspend_destroy_bbs(ctx);

      llvm::BasicBlock *resume_bb = llvm::BasicBlock::Create(*TheContext, "resume", ctx.llvm_fn);

      llvm::SwitchInst *sw = Builder->CreateSwitch(suspend_res, ctx.coro_suspend_bb, 2);
      sw->addCase(Builder->getInt8(0), resume_bb);
      sw->addCase(Builder->getInt8(1), ctx.coro_destroy_bb);
      
      Builder->SetInsertPoint(resume_bb);

      if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
        llvm::Value *zero = llvm::ConstantInt::get(ret_ty, 0);
        put_result(ctx, pn->lvals.v[0], zero);
      }
      return true;
    }

    // issues/022 follow-up: mirrors the __pyc_net_wait_read__/
    // __pyc_net_wait_write__ suspend/resume shape immediately above,
    // but registers a timed wakeup (_CG_event_loop_sleep) instead of
    // an fd -- same C-backend counterpart, _CG_Await_Sleep in
    // pyc_c_runtime.h.
    if (strcmp(fn_name, "__pyc_sleep__") == 0) {
      if (args.size() < 1) return false;
      llvm::Value *seconds = args[0];
      llvm::Type *dbl_ty = llvm::Type::getDoubleTy(*TheContext);
      if (seconds->getType() != dbl_ty) {
        if (!seconds->getType()->isFloatingPointTy()) return false;
        seconds = Builder->CreateFPExt(seconds, dbl_ty);
      }

      llvm::Type *void_ty = llvm::Type::getVoidTy(*TheContext);
      std::vector<llvm::Type *> sleep_tys = {llvm::PointerType::getUnqual(*TheContext), dbl_ty};
      llvm::Function *sleep_fn = get_runtime_helper("_CG_event_loop_sleep", void_ty, sleep_tys);
      Builder->CreateCall(sleep_fn, {ctx.coro_hdl, seconds});

      llvm::Function *save_fn = get_intrinsic_decl(llvm::Intrinsic::coro_save);
      llvm::Value *save_res = Builder->CreateCall(save_fn, {ctx.coro_hdl});
      llvm::Function *suspend_fn = get_intrinsic_decl(llvm::Intrinsic::coro_suspend);
      llvm::Value *suspend_res = Builder->CreateCall(suspend_fn, {save_res, Builder->getFalse()});

      ensure_coro_suspend_destroy_bbs(ctx);

      llvm::BasicBlock *resume_bb = llvm::BasicBlock::Create(*TheContext, "resume", ctx.llvm_fn);

      llvm::SwitchInst *sw = Builder->CreateSwitch(suspend_res, ctx.coro_suspend_bb, 2);
      sw->addCase(Builder->getInt8(0), resume_bb);
      sw->addCase(Builder->getInt8(1), ctx.coro_destroy_bb);

      Builder->SetInsertPoint(resume_bb);

      if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
        llvm::Value *zero = llvm::ConstantInt::get(ret_ty, 0);
        put_result(ctx, pn->lvals.v[0], zero);
      }
      return true;
    }

    // A generator's yielded value comes back from _CG_generator_value
    // (pyc_runtime.c) as the i64 word the yield stored (P_prim_yield):
    // call it as returning i64, whatever the site's declared type, and
    // reinterpret the word as that type. Declared as returning a double, the
    // call read the return register a long long never sets.
    if (strcmp(fn_name, "_CG_generator_value") == 0) {
      llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
      llvm::Function *gfn = get_runtime_helper(fn_name, i64, param_tys);
      llvm::Value *w = Builder->CreateCall(gfn, args);
      if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
        llvm::Value *res;
        if (ret_ty->isPointerTy())
          res = Builder->CreateIntToPtr(w, ret_ty);
        else if (ret_ty->isDoubleTy())
          res = Builder->CreateBitCast(w, ret_ty);
        else if (ret_ty->isFloatTy())
          res = Builder->CreateBitCast(Builder->CreateTrunc(w, Builder->getInt32Ty()), ret_ty);
        else if (ret_ty->isIntegerTy())
          res = Builder->CreateZExtOrTrunc(w, ret_ty);
        else
          return false;
        put_result(ctx, pn->lvals.v[0], res);
      }
      return true;
    }

    llvm::Function *fn = get_runtime_helper(fn_name, ret_ty, param_tys);
    // The function may already be declared with other integer widths: by a
    // helper codegen emits itself (get_div_zero_fn's `exit(i32)`) or by a
    // __pyc_c_call__ elsewhere with other types (pyc's `"::exit", int, c`
    // passes an i64). Call it as declared, as C's prototype would.
    llvm::FunctionType *fty = fn->getFunctionType();
    if (fty->getNumParams() == args.size())
      for (size_t i = 0; i < args.size(); ++i) {
        llvm::Type *want = fty->getParamType(i);
        if (args[i]->getType() != want && args[i]->getType()->isIntegerTy() && want->isIntegerTy())
          args[i] = Builder->CreateSExtOrTrunc(args[i], want);
      }
    llvm::Value *res = Builder->CreateCall(fn, args);
    if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
      llvm::Type *got = fty->getReturnType();
      if (got->isVoidTy())
        res = llvm::Constant::getNullValue(ret_ty);
      else if (got != ret_ty && got->isIntegerTy() && ret_ty->isIntegerTy())
        res = Builder->CreateSExtOrTrunc(res, ret_ty);
      put_result(ctx, pn->lvals.v[0], res);
    }
    return true;
  }

  // __pyc_format_string__(fmt, arg) → _CG_format_string(fmt, [fields...])
  // Mirrors format_string_codegen in python_ifa_main.cc: rvals[2]=fmt,
  // rvals[3]=arg (single value or struct/record tuple).
  if (strcmp(name, "__pyc_format_string__") == 0) {
    if (pn->rvals.n < 4) return false;
    Var *fmt_var = pn->rvals.v[2];
    Var *arg_var = pn->rvals.v[3];
    if (!fmt_var || !arg_var) return false;
    llvm::Value *fmt = value_for_var(ctx, fmt_var);
    if (!fmt) return false;
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    // issues/040: same fix as format_string_codegen (python_ifa_main.cc)
    // -- a %d/%i/.../%c spec receiving a float value (or %f/%e/.../%G
    // receiving an int) is UB in C varargs (wrong register class on
    // x86-64 SysV); coerce when the format string is a compile-time
    // constant we can parse here. See that function's comment for the
    // full rationale; kept in sync rather than shared, matching how
    // the two backends' emitters already duplicate this primitive's
    // core logic independently.
    cchar *cfmt = fmt_var->sym ? fmt_var->sym->constant : nullptr;
    Vec<char> convs;
    if (cfmt) {
      for (cchar *p = cfmt; *p; p++) {
        if (*p != '%') continue;
        p++;
        if (*p == '%') continue;
        while (*p && (strchr("-+ #0", *p) || (*p >= '0' && *p <= '9') || *p == '.')) p++;
        if (*p) convs.add(*p);
      }
    }
    // issues/165: _CG_widen_int_convs (pyc_c_runtime.h) rewrites a Python
    // `%d` to `%lld`, so an integer argument must really be 64 bits --
    // `_CG_bool` (i8) and a 32-bit int are not. Widen them here, the way
    // format_string_codegen does for the C backend. `%c` still consumes
    // an `int`, and the rewrite leaves it alone, so that one narrows to
    // i32 instead. conv == 0 means the format string is not a constant:
    // widen an integer anyway and leave a float alone.
    auto is_num = [&](Sym *t) {
      return t && (t->num_kind == IF1_NUM_KIND_INT || t->num_kind == IF1_NUM_KIND_UINT ||
                   t->num_kind == IF1_NUM_KIND_FLOAT || t == sym_bool);
    };
    auto coerce = [&](llvm::Value *v, Sym *val_ty, char conv) -> llvm::Value * {
      if (!v || !is_num(val_ty)) return v;
      llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
      llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
      llvm::Type *f64 = llvm::Type::getDoubleTy(*TheContext);
      bool is_float = val_ty->num_kind == IF1_NUM_KIND_FLOAT;
      bool is_unsigned = val_ty->num_kind == IF1_NUM_KIND_UINT || val_ty == sym_bool;
      if (!conv) {
        if (!is_float && v->getType()->isIntegerTy() && v->getType() != i64)
          return is_unsigned ? Builder->CreateZExt(v, i64) : Builder->CreateSExt(v, i64);
        return v;
      }
      if (strchr("diouxX", conv)) {
        if (is_float || v->getType()->isFloatingPointTy()) return Builder->CreateFPToSI(v, i64);
        if (v->getType() == i64) return v;
        if (v->getType()->isIntegerTy())
          return is_unsigned ? Builder->CreateZExt(v, i64) : Builder->CreateSExt(v, i64);
        return v;
      }
      if (conv == 'c') {
        if (is_float || v->getType()->isFloatingPointTy()) return Builder->CreateFPToSI(v, i32);
        if (v->getType() == i32) return v;
        if (v->getType()->isIntegerTy()) {
          unsigned bits = v->getType()->getIntegerBitWidth();
          if (bits > 32) return Builder->CreateTrunc(v, i32);
          if (bits < 32) return is_unsigned ? Builder->CreateZExt(v, i32) : Builder->CreateSExt(v, i32);
        }
        return v;
      }
      if (strchr("feEgGF", conv)) {
        if (v->getType()->isFloatingPointTy()) return v;
        if (v->getType()->isIntegerTy())
          return is_unsigned ? Builder->CreateUIToFP(v, f64) : Builder->CreateSIToFP(v, f64);
      }
      return v;
    };
    // Collect args: fmt + expanded tuple fields (or single arg).
    std::vector<llvm::Value *> args;
    args.push_back(fmt);
    bool is_tuple = arg_var->type && arg_var->type->type_kind == Type_RECORD &&
                    !cg_has_classtag(arg_var->type) && arg_var->type->has.n > 0;
    if (is_tuple) {
      llvm::StructType *rec_ty = sym_to_llvm_struct(arg_var->type);
      llvm::Value *rec = value_for_var(ctx, arg_var);
      if (!rec || !rec_ty) return false;
      for (int fi = 0; fi < (int)rec_ty->getNumElements(); fi++) {
        llvm::Type *ft = rec_ty->getElementType(fi);
        if (ft->isArrayTy()) {  // ifa/201: a member that does not exist
          args.push_back(llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext)));
          continue;
        }
        llvm::Value *gep = Builder->CreateStructGEP(rec_ty, rec, fi);
        llvm::Value *fv = Builder->CreateLoad(ft, gep);
        if (fi < arg_var->type->has.n)
          fv = coerce(fv, arg_var->type->has[fi]->type, fi < convs.n ? convs[fi] : 0);
        args.push_back(fv);
      }
    } else {
      llvm::Value *av = value_for_var(ctx, arg_var);
      if (!av) return false;
      av = coerce(av, arg_var->type, convs.n == 1 ? convs[0] : 0);
      args.push_back(av);
    }
    // Declare as varargs: ptr (char *str, ...)
    llvm::FunctionType *ft = llvm::FunctionType::get(ptr_ty, {ptr_ty}, /*isVarArg=*/true);
    llvm::FunctionCallee fn = TheModule->getOrInsertFunction("_CG_format_string", ft);
    llvm::Value *res = Builder->CreateCall(ft, fn.getCallee(), args);
    if (pn->lvals.n > 0 && pn->lvals.v[0])
      put_result(ctx, pn->lvals.v[0], res);
    return true;
  }

  if (strcmp(name, "__pyc_to_str__") == 0) {
    if (pn->rvals.n >= 3) {
      Var *v = pn->rvals.v[2];
      char buf[256];
      if (Sym *c = cg_builtin_class_named(v)) {
        snprintf(buf, sizeof(buf), "<class '%s'>", if1->callback->class_display_name(c));
      } else {
        snprintf(buf, sizeof(buf), "<instance>");
      }
      llvm::Value *cv = materialize_pyc_string(dupstr(buf));
      if (pn->lvals.n > 0 && pn->lvals.v[0]) {
        put_result(ctx, pn->lvals.v[0], cv);
      }
      return true;
    }
  }

  // issues/172: the value a next() resume delivers to a recorded scalar
  // send cell -- a zero of the result's type (python_ifa_main.cc's
  // resume_none_codegen; None is a null pointer, which is also zero).
  // __pyc_accommodation__ (python_ifa_main.cc) is a compile-time
  // declaration; it emits nothing.
  if (strcmp(name, "__pyc_accommodation__") == 0) {
    if (pn->lvals.n > 0 && pn->lvals.v[0]) {
      llvm::Type *t = sym_to_llvm_type(pn->lvals.v[0]->type);
      if (t && !t->isVoidTy()) put_result(ctx, pn->lvals.v[0], llvm::Constant::getNullValue(t));
    }
    return true;
  }

  if (strcmp(name, "__pyc_resume_none__") == 0) {
    if (pn->lvals.n > 0 && pn->lvals.v[0]) {
      llvm::Type *t = sym_to_llvm_type(pn->lvals.v[0]->type);
      if (!t || t->isVoidTy()) t = llvm::PointerType::getUnqual(*TheContext);
      put_result(ctx, pn->lvals.v[0], llvm::Constant::getNullValue(t));
    }
    return true;
  }

  // print / println: emit type-specific printf calls, mirroring
  // the C backend's cg_writeln.  Using a single typed _CG_println
  // declaration causes LLVM verification failures when arguments
  // are i1, double, or ptr (type mismatch against the first-seen
  // i32 declaration).
  if (strcmp(name, "print") == 0 || strcmp(name, "println") == 0) {
    bool do_nl = (strcmp(name, "println") == 0);
    llvm::Type *i32_ty = llvm::Type::getInt32Ty(*TheContext);
    llvm::Type *dbl_ty = llvm::Type::getDoubleTy(*TheContext);
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    llvm::FunctionType *printf_ty =
        llvm::FunctionType::get(i32_ty, {ptr_ty}, /*isVarArg=*/true);
    llvm::FunctionCallee printf_fn =
        TheModule->getOrInsertFunction("printf", printf_ty);

    for (int i = 2; i < pn->rvals.n; i++) {
      Var *v = pn->rvals.v[i];
      if (!v) continue;
      bool last_nl = (i == pn->rvals.n - 1) && do_nl;
      Sym *t = v->type;

      // For string constants, materialise the char* directly from the
      // constant Sym so we bypass value_for_var returning ptr null
      // (which happens when FA leaves v->type unresolved for literals).
      Sym *cs = get_constant(v);
      bool is_str = (t == sym_string) ||
                    (sym_string && t && sym_string->specializers.set_in(t)) ||
                    (cs && cs->imm.const_kind == IF1_CONST_KIND_STRING);
      if (is_str) {
        llvm::Value *str_val = nullptr;
        if (cs && cs->imm.const_kind == IF1_CONST_KIND_STRING && cs->imm.v_string)
          str_val = materialize_pyc_string(cs->imm.v_string, cs->imm.v_len);
        if (!str_val) str_val = value_for_var(ctx, v);
        if (str_val) {
          cchar *fmt = last_nl ? "%s\n" : "%s";
          llvm::Value *fmt_v = Builder->CreateGlobalString(fmt, ".fmt");
          // str_val can be a compile-time or runtime null pointer when
          // FA leaves the Var's type unresolved (see comment above).
          // printf's "%s" NULL -> "(null)" behavior is a non-portable
          // glibc extension that LLVM's libcall simplification
          // (printf("%s\n", x) -> puts(x)) silently defeats at -O2 --
          // puts() has no such NULL handling and segfaults. Never pass
          // a possibly-null pointer to printf; substitute a literal
          // "(null)" string ourselves instead.
          llvm::Value *null_str =
              Builder->CreateGlobalString("(null)", ".nullstr");
          llvm::Value *is_null = Builder->CreateICmpEQ(
              str_val, llvm::ConstantPointerNull::get(
                           llvm::cast<llvm::PointerType>(str_val->getType())));
          llvm::Value *safe_str =
              Builder->CreateSelect(is_null, null_str, str_val);
          Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v, safe_str});
        }
        continue;
      }

      llvm::Value *val = value_for_var(ctx, v);
      if (!val) return false;
      llvm::Type *vty = val->getType();

      if (vty->isIntegerTy(1)) {
        // Boolean: zero-extend to i32, print as unsigned.
        cchar *fmt = last_nl ? "%u\n" : "%u";
        llvm::Value *fmt_v = Builder->CreateGlobalString(fmt, ".fmt");
        llvm::Value *ext = Builder->CreateZExt(val, i32_ty, "zext");
        Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v, ext});
      } else if (vty->isIntegerTy(64)) {
        bool is_signed = !(t == sym_uint64);
        cchar *fmt = last_nl ? (is_signed ? "%lld\n" : "%llu\n")
                             : (is_signed ? "%lld"   : "%llu");
        llvm::Value *fmt_v = Builder->CreateGlobalString(fmt, ".fmt");
        Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v, val});
      } else if (vty->isIntegerTy()) {
        bool is_signed = !(t == sym_bool || t == sym_uint8 || t == sym_uint16 ||
                           t == sym_uint32);
        cchar *fmt = last_nl ? (is_signed ? "%d\n" : "%u\n")
                             : (is_signed ? "%d"   : "%u");
        llvm::Value *fmt_v = Builder->CreateGlobalString(fmt, ".fmt");
        llvm::Value *ext =
            is_signed ? Builder->CreateSExt(val, i32_ty, "sext")
                      : Builder->CreateZExt(val, i32_ty, "zext");
        Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v, ext});
      } else if (vty->isFloatingPointTy()) {
        // The shortest decimal that round-trips, as the C backend's
        // _CG_float_printf writes it; `%g` kept six digits, so the two
        // backends printed 3.14 + 2.0 differently.
        cchar *fmt = last_nl ? "%s\n" : "%s";
        llvm::Value *fmt_v = Builder->CreateGlobalString(fmt, ".fmt");
        llvm::Value *dv =
            vty->isDoubleTy() ? val
                              : Builder->CreateFPExt(val, dbl_ty, "fpext");
        llvm::FunctionCallee repr_fn = TheModule->getOrInsertFunction(
            "_CG_str_from_float", llvm::FunctionType::get(ptr_ty, {dbl_ty}, false));
        llvm::Value *s = Builder->CreateCall(repr_fn, {dv}, "frepr");
        Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v, s});
      } else {
        // Pointer or other opaque type: skip (unsupported).
        cchar *ph = last_nl ? "<unsupported>\n" : "<unsupported>";
        llvm::Value *fmt_v = Builder->CreateGlobalString(ph, ".fmt");
        Builder->CreateCall(printf_ty, printf_fn.getCallee(), {fmt_v});
      }
    }

    if (pn->rvals.n < 3 && do_nl) {
      // Empty println(): just a newline.
      llvm::Value *nl = Builder->CreateGlobalString("\n", ".nl");
      Builder->CreateCall(printf_ty, printf_fn.getCallee(), {nl});
    }

    if (pn->lvals.n > 0 && pn->lvals.v[0]) {
      llvm::Type *ret_ty = sym_to_llvm_type(pn->lvals.v[0]->type);
      if (ret_ty && !ret_ty->isVoidTy())
        put_result(ctx, pn->lvals.v[0], llvm::Constant::getNullValue(ret_ty));
    }
    return true;
  }

  // Default named-prim route: `_CG_<name>(rvals[2..])`.
  char helper[256];
  snprintf(helper, sizeof(helper), "_CG_%s", name);

  std::vector<llvm::Type *> param_tys;
  std::vector<llvm::Value *> args;
  for (int i = 2; i < pn->rvals.n; i++) {
    Var *v = pn->rvals.v[i];
    if (!v) continue;
    llvm::Value *val = value_for_var(ctx, v);
    if (!val) return false;
    args.push_back(val);
    param_tys.push_back(val->getType());
  }

  llvm::Type *ret_ty = llvm::Type::getVoidTy(*TheContext);
  if (pn->lvals.n > 0 && pn->lvals.v[0] && pn->lvals.v[0]->type) {
    ret_ty = sym_to_llvm_type(pn->lvals.v[0]->type);
    if (!ret_ty) ret_ty = llvm::Type::getVoidTy(*TheContext);
  }

  llvm::Function *fn = get_runtime_helper(helper, ret_ty, param_tys);
  llvm::Value *res = Builder->CreateCall(fn, args);
  if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
    put_result(ctx, pn->lvals.v[0], res);
  }
  return true;
}

bool emit_send_default_prim(EmitCtx &ctx, PNode *pn) {
  // Port of cg.cc's write_cg_macro_call (`_CG_<name>` route).
  // Used for any prim that doesn't have a structural handler.
  // Note: P_prim_primitive goes through emit_send_primitive,
  // not here — it has its own name-from-rvals[1] dispatch.
  if (!pn || !pn->prim || !pn->prim->name) return false;
  cchar *name = pn->prim->name;
  char helper[256];
  snprintf(helper, sizeof(helper), "_CG_%s", name);

  // Collect args.  cg.cc:706-715: `start = 2 if rvals[0]==
  // sym_primitive else 1`.
  int start = 1;
  if (pn->rvals.n > 0 && pn->rvals.v[0] &&
      pn->rvals.v[0]->sym == sym_primitive) start = 2;

  std::vector<llvm::Type *> param_tys;
  std::vector<llvm::Value *> args;
  for (int i = start; i < pn->rvals.n; i++) {
    Var *v = pn->rvals.v[i];
    if (!v) continue;
    llvm::Value *val = value_for_var(ctx, v);
    if (!val) return false;
    args.push_back(val);
    param_tys.push_back(val->getType());
  }

  llvm::Type *ret_ty = llvm::Type::getVoidTy(*TheContext);
  if (pn->lvals.n > 0 && pn->lvals.v[0] && pn->lvals.v[0]->type) {
    ret_ty = sym_to_llvm_type(pn->lvals.v[0]->type);
    if (!ret_ty) ret_ty = llvm::Type::getVoidTy(*TheContext);
  }

  llvm::Function *fn =
      get_runtime_helper(helper, ret_ty, param_tys);
  llvm::Value *res = Builder->CreateCall(fn, args);
  if (pn->lvals.n > 0 && pn->lvals.v[0] && !ret_ty->isVoidTy()) {
    put_result(ctx, pn->lvals.v[0], res);
  }
  return true;
}

// (issue 069: tuple __lt__/__eq__ are now plain-Python constant-index
// folds in __pyc__/04_sequence.py; the LLVM tuple-compare emitters that
// mirrored cg.cc's were removed with the tuple_lt/eq primitives.)

class LLVMEmitter : public VirtualCGEmitter {
  EmitCtx &ctx;
 public:
  LLVMEmitter(EmitCtx &ctx) : ctx(ctx) {}
  void emit_move(PNode *pn) override { ::emit_move(ctx, pn); }
  bool emit_send_unaryop(PNode *pn) override { return ::emit_send_unaryop(ctx, pn); }
  bool emit_send_binop(PNode *pn) override { return ::emit_send_binop(ctx, pn); }
  bool emit_send_period(PNode *pn) override { return ::emit_send_period(ctx, pn); }
  bool emit_send_setter(PNode *pn) override { return ::emit_send_setter(ctx, pn); }
  bool emit_send_new(PNode *pn) override { return ::emit_send_new(ctx, pn); }
  bool emit_send_clone(PNode *pn) override { return ::emit_send_clone(ctx, pn); }
  bool emit_send_len(PNode *pn) override { return ::emit_send_len(ctx, pn); }
  bool emit_send_typeof(PNode *pn) override { return ::emit_send_typeof(ctx, pn); }
  bool emit_send_strcat(PNode *pn) override { return ::emit_send_strcat(ctx, pn); }
  bool emit_send_is(PNode *pn) override { return ::emit_send_is(ctx, pn); }
  bool emit_send_coerce(PNode *pn) override { return ::emit_send_coerce(ctx, pn); }
  bool emit_send_make(PNode *pn) override { return ::emit_send_make(ctx, pn); }
  bool emit_send_index_load(PNode *pn) override { return ::emit_send_index_load(ctx, pn); }
  bool emit_send_index_store(PNode *pn) override { return ::emit_send_index_store(ctx, pn); }
  bool emit_send_sizeof(PNode *pn) override { return ::emit_send_sizeof(ctx, pn); }
  bool emit_send_primitive(PNode *pn) override { return ::emit_send_primitive(ctx, pn); }
  bool emit_send_default_prim(PNode *pn) override { return ::emit_send_default_prim(ctx, pn); }
  // ifa/issues/181: the prims no emitter above claims, each handled on
  // purpose. Anything else is a compile error (virtual_cg_emit_send).
  bool emit_send_unhandled(PNode *pn) override {
    int idx = pn->prim->index;
    // A method-slot store (`obj.__len__ = <fun>`) in a builtin-class
    // prototype. The stored value is a function, which has no LLVM value
    // here by design (see emit_move: materializing those addresses
    // pollutes vector prototypes). Method pointers are installed at clone
    // time from cg_new_to_val_map instead, which is what dispatch reads.
    if (idx == P_prim_setter && pn->rvals.n >= 5 && fun_sym_for_var(pn->rvals.v[4])) return true;
    // A store of a FAKE value -- a frontend marker that only declares the
    // field (a frontend placeholder whose Sym is `is_fake`). The C
    // backend gives fake Vars no C name and emits no store; same here.
    if (idx == P_prim_setter && pn->rvals.n >= 5 && pn->rvals.v[4] && pn->rvals.v[4]->sym &&
        pn->rvals.v[4]->sym->is_fake)
      return true;
    // An attribute read the emitter cannot resolve: refused, as cg.cc
    // does (ifa/102), except on a None-only receiver, which raised.
    if (idx == P_prim_period) {
      // ifa/185 (doom), as in cg.cc: a read kept live only for its None
      // check (already emitted, codegen_common) has a dead result and
      // nothing to load.
      if (pn->lvals.n && pn->lvals.v[0] && !pn->lvals.v[0]->live) return true;
      // issues/255: a bound method nothing calls (its closure was dropped,
      // remove_unused_closures). No test reads the value, only its type.
      bool dropped = false;
      if (pn->lvals.n && pn->lvals.v[0] && !pn->lvals.v[0]->type)
        form_AVarMapElem(x, pn->lvals.v[0]->avars) dropped = dropped || (x->value && x->value->unused_closures);
      if (dropped) {
        put_result(ctx, pn->lvals.v[0], value_for_var(ctx, pn->rvals.v[1]));
        return true;
      }
      // ifa/102, as in cg.cc: a live read on a receiver that can only be
      // None is CPython's AttributeError. Nothing to load after it, but the
      // result needs a value for the code after it to emit.
      if (pn->rvals.n > 3 && pn->rvals.v[1] && pn->rvals.v[1]->type == sym_nil_type && pn->rvals.v[3]->sym->is_symbol) {
        ::emit_none_check(ctx, pn->rvals.v[1], pn->rvals.v[3]->sym->name);
        Var *dst = pn->lvals.n ? pn->lvals.v[0] : nullptr;
        if (dst && dst->type)
          if (llvm::Type *t = sym_to_llvm_type(dst->type); t && !t->isVoidTy())
            put_result(ctx, dst, llvm::Constant::getNullValue(t));
        return true;
      }
      codegen_fail(pn, "the attribute read is not a field of the receiver's type (ifa/102)");
    }
    return false;
  }
  void emit_send_call(PNode *pn) override { ::emit_send_call(ctx, pn); }
  void emit_none_check(Var *recv, cchar *sel) override { ::emit_none_check(ctx, recv, sel); }
  
  bool emit_send_any_prim(PNode *pn) override {
    if (!pn || !pn->prim) return false;
    if (pn->prim->index == P_prim_id) {
      // id(x): address (pointers) or value bits (ints) as i64 --
      // mirrors cg.cc's c_prim_any: `(_CG_int64)(uintptr_t)x`.
      if (pn->lvals.n < 1 || pn->rvals.n < 3) return false;
      Var *dst_var = pn->lvals.v[0];
      llvm::Value *v = value_for_var(ctx, pn->rvals.v[2]);
      // ifa/issues/181: a function-typed value has no LLVM value -- the
      // backend drops is_fun formals from signatures -- so `id(f)` (and
      // hash(f), which is id) declined and was silently emitted as
      // nothing: hash(f) == hash(g) came out True. In IFA a function is
      // its own singleton type, so the value IS known.
      if (!v)
        if (Sym *f = fun_sym_for_var(pn->rvals.v[2])) v = fun_identity_token(f);
      if (!dst_var || !v) return false;
      llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
      llvm::Value *res;
      if (v->getType()->isPointerTy())
        res = Builder->CreatePtrToInt(v, i64, "id");
      else if (v->getType()->isIntegerTy())
        res = Builder->CreateZExtOrTrunc(v, i64, "id");
      else if (v->getType()->isDoubleTy() || v->getType()->isFloatTy())
        res = Builder->CreateBitCast(
            v->getType()->isDoubleTy() ? v : Builder->CreateFPExt(v, llvm::Type::getDoubleTy(*TheContext)), i64,
            "id");
      else
        return false;
      put_result(ctx, dst_var, res);
      return true;
    }
    if (pn->prim->index == P_prim_await) {
      // issues/022: chain into the awaited coroutine via the event
      // loop instead of just suspending and hoping (see
      // async_state_struct_type's comment for the full rationale and
      // why this, not hand-rolled symmetric transfer). rvals[2] is
      // the awaited expression -- an is_async call's result, which
      // coro_return_value makes a `ptr` to the AWAITED coroutine's
      // own async_state, smuggled through whatever int64 type FA
      // inferred for the call (mirrors P_prim_yield's int64
      // smuggling below, reversed here).
      if (ctx.coro_hdl && ctx.async_state && pn->rvals.n >= 3 && pn->rvals.v[2]) {
        llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
        llvm::Value *awaited = value_for_var(ctx, pn->rvals.v[2]);
        if (awaited && awaited->getType()->isIntegerTy())
          awaited = Builder->CreateIntToPtr(awaited, ptr_ty);

        if (awaited) {
          // Tell the awaited coroutine who to wake up once it's done.
          Builder->CreateStore(ctx.async_state, async_state_field(awaited, AsyncState_Awaiter));
          // Hand it to the event loop -- it does not run inline here.
          llvm::Value *awaited_hdl = Builder->CreateLoad(ptr_ty, async_state_field(awaited, AsyncState_CoroHdl));
          llvm::Function *spawn_fn = get_runtime_helper(
              "_CG_event_loop_spawn", llvm::Type::getVoidTy(*TheContext), {ptr_ty});
          Builder->CreateCall(spawn_fn, {awaited_hdl});
        }

        // Genuinely suspend myself -- do NOT enqueue myself; the
        // awaited coroutine's own completion (the P_prim_reply
        // epilogue, emit_block_terminator) does that once it's done,
        // via the `awaiter` link just stored above.
        llvm::Function *save_fn = get_intrinsic_decl(llvm::Intrinsic::coro_save);
        llvm::Value *save_res = Builder->CreateCall(save_fn, {ctx.coro_hdl});
        llvm::Function *suspend_fn = get_intrinsic_decl(llvm::Intrinsic::coro_suspend);
        llvm::Value *suspend_res = Builder->CreateCall(suspend_fn, {save_res, Builder->getFalse()});

        // See ensure_coro_suspend_destroy_bbs: suspend_ret_bb must not
        // call llvm.coro.end (it isn't a real end, just "suspended,
        // resume me later"), and destroy_bb gets its own
        // non-fallthrough coro.end.
        ensure_coro_suspend_destroy_bbs(ctx);

        llvm::BasicBlock *resume_bb = llvm::BasicBlock::Create(*TheContext, "resume", ctx.llvm_fn);

        llvm::SwitchInst *sw = Builder->CreateSwitch(suspend_res, ctx.coro_suspend_bb, 2);
        sw->addCase(Builder->getInt8(0), resume_bb);
        sw->addCase(Builder->getInt8(1), ctx.coro_destroy_bb);

        Builder->SetInsertPoint(resume_bb);

        // Resumed (by the awaited coroutine waking me on its own
        // completion) -- its result is ready in its own async_state,
        // smuggled through i64 the same way the epilogue stored it
        // (coro_return_value/the P_prim_reply handling: ptrtoint for
        // a pointer-typed return, e.g. a string). Convert back to
        // the await expression's own declared type explicitly here
        // -- put_result's implicit ptr<->int fixup only applies when
        // storing into an alloca or global slot; a plain SSA-cached
        // result (the common case for a non-loop-carried `val =
        // await ...`) skips that path entirely, so an unconverted
        // i64 handed to a pointer-typed consumer (e.g. `print()` on
        // an awaited string) is a real type mismatch, not just a
        // style nit -- confirmed via LLVM's own verifier rejecting
        // it ("Call parameter type does not match function
        // signature") once a non-int await result was tested.
        if (awaited && pn->lvals.n > 0 && pn->lvals.v[0]) {
          llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
          llvm::Value *result = Builder->CreateLoad(i64, async_state_field(awaited, AsyncState_Value));
          llvm::Type *want = sym_to_llvm_type(pn->lvals.v[0]->type);
          if (want && want->isPointerTy())
            result = Builder->CreateIntToPtr(result, want);
          else if (want && want->isIntegerTy() && want != i64)
            result = Builder->CreateSExtOrTrunc(result, want);
          put_result(ctx, pn->lvals.v[0], result);
        }
      }
      return true;
    }
    if (pn->prim->index == P_prim_yield) {
      // issues/014 (LLVM backend): same suspend/resume shape as
      // P_prim_await above, but a yield also carries a value out
      // (rvals[2], the yielded expression) and receives one back in
      // (lvals[0], what `x = yield foo` evaluates to on the next
      // resume) -- via ctx.gen_state's value/sent fields, since
      // there's no reachable-from-outside promise for LLVM
      // coroutines (see gen_state_struct_type). Mirrors
      // pyc_c_runtime.h's yield_value/yield_awaiter for the C
      // backend.
      if (ctx.coro_hdl && ctx.gen_state) {
        llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);

        if (pn->rvals.n >= 3 && pn->rvals.v[2]) {
          llvm::Value *yval = value_for_var(ctx, pn->rvals.v[2]);
          if (yval) {
            llvm::Value *yval64;
            if (yval->getType()->isPointerTy())
              yval64 = Builder->CreatePtrToInt(yval, i64);
            else if (yval->getType()->isIntegerTy())
              yval64 = Builder->CreateZExtOrTrunc(yval, i64);
            else if (yval->getType()->isDoubleTy())
              // A float keeps its bits; _CG_generator_value's call site
              // bitcasts them back (emit_c_call).
              yval64 = Builder->CreateBitCast(yval, i64);
            else if (yval->getType()->isFloatTy())
              yval64 = Builder->CreateZExt(Builder->CreateBitCast(yval, Builder->getInt32Ty()), i64);
            else
              yval64 = Builder->getInt64(0);
            Builder->CreateStore(yval64, gen_state_field(ctx, GenState_Value));
          }
        }

        llvm::Function *save_fn = get_intrinsic_decl(llvm::Intrinsic::coro_save);
        llvm::Value *save_res = Builder->CreateCall(save_fn, {ctx.coro_hdl});
        llvm::Function *suspend_fn = get_intrinsic_decl(llvm::Intrinsic::coro_suspend);
        llvm::Value *suspend_res = Builder->CreateCall(suspend_fn, {save_res, Builder->getFalse()});

        ensure_coro_suspend_destroy_bbs(ctx);

        llvm::BasicBlock *resume_bb = llvm::BasicBlock::Create(*TheContext, "resume", ctx.llvm_fn);

        llvm::SwitchInst *sw = Builder->CreateSwitch(suspend_res, ctx.coro_suspend_bb, 2);
        sw->addCase(Builder->getInt8(0), resume_bb);
        sw->addCase(Builder->getInt8(1), ctx.coro_destroy_bb);

        Builder->SetInsertPoint(resume_bb);

        if (pn->lvals.n > 0 && pn->lvals.v[0]) {
          llvm::Value *sent = Builder->CreateLoad(i64, gen_state_field(ctx, GenState_Sent));
          put_result(ctx, pn->lvals.v[0], sent);
        }
      }
      return true;
    }
    return false;
  }
};

void emit_send(EmitCtx &ctx, PNode *pn) {
  LLVMEmitter emitter(ctx);
  virtual_cg_emit_send(&emitter, pn);
}

// -------------------------------------------------------------
// emit_send_call — regular function call.  R.2.12: full
// MPosition-aware arg routing + closure unpack FIELD_LOAD
// per formal.  Mirrors cg.cc:write_send (lines 717-735) +
// cg_normalize_v2.cc:lower_send_call (lines 1565-1672).
// -------------------------------------------------------------

static void emit_send_call_impl(EmitCtx &ctx, PNode *pn);

// ifa/issues/181: a call whose live result was never produced. The
// emitter below has many exits that give up on a dispatch it cannot
// resolve (no candidate, an ambiguous {list, tuple} receiver, a callee
// with no body) and used to return with the result unassigned, so the
// next reader saw no value and was silently dropped too. The C backend
// emits `assert(!"runtime error: matching function not found")` at the
// same sites. Do the same: trap at run time, and give the result a
// defined value so the code after it still emits.
// ifa/issues/165, 184: branch to a noreturn `_CG_none_receiver(sel)` when
// `recv` is NULL (None).
void emit_none_check(EmitCtx &ctx, Var *recv, cchar *sel) {
  llvm::Value *rv = value_for_var(ctx, recv);
  // ifa/issues/184: as in cg.cc, a missing receiver is an error, not a
  // reason to skip the check.
  if (!rv) fail("internal error: the None check on the receiver of '%s' has no receiver value (ifa/issues/184)", sel ? sel : "?");
  // issues/048: a {None, S} receiver is None by its flag.
  bool opt = is_nil_scalar_llvm_type(rv->getType());
  if (!opt && !rv->getType()->isPointerTy()) return;
  llvm::Function *cur = Builder->GetInsertBlock()->getParent();
  llvm::BasicBlock *null_bb = llvm::BasicBlock::Create(*TheContext, "none.recv", cur);
  llvm::BasicBlock *ok_bb = llvm::BasicBlock::Create(*TheContext, "none.ok", cur);
  llvm::Value *isnone = opt ? Builder->CreateICmpNE(Builder->CreateExtractValue(rv, 1), Builder->getInt8(0))
                            : Builder->CreateIsNull(rv);
  Builder->CreateCondBr(isnone, null_bb, ok_bb);
  Builder->SetInsertPoint(null_bb);
  llvm::Type *p_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::FunctionType *ft = llvm::FunctionType::get(llvm::Type::getVoidTy(*TheContext), {p_ty}, false);
  llvm::FunctionCallee fn = TheModule->getOrInsertFunction("_CG_none_receiver", ft);
  Builder->CreateCall(ft, fn.getCallee(), {Builder->CreateGlobalString(sel ? sel : "?")});
  Builder->CreateUnreachable();
  Builder->SetInsertPoint(ok_bb);
}

void emit_send_call(EmitCtx &ctx, PNode *pn) {
  Var *dst = (pn && pn->lvals.n) ? pn->lvals.v[0] : nullptr;
  llvm::Type *dst_ty = (dst && dst->live && dst->type) ? sym_to_llvm_type(dst->type) : nullptr;
  bool watch = dst_ty && !dst_ty->isVoidTy() && dst->type != sym_nil_type;
  Var *saved = ctx.watch_result;
  bool saved_put = ctx.watch_result_put;
  ctx.watch_result = watch ? dst : nullptr;
  ctx.watch_result_put = false;
  emit_send_call_impl(ctx, pn);
  bool produced = ctx.watch_result_put;
  ctx.watch_result = saved;
  ctx.watch_result_put = saved_put;
  if (watch && !produced && Builder->GetInsertBlock() && !bb_has_terminator(Builder->GetInsertBlock())) {
    codegen_unresolved_send(pn, ctx.fn ? ctx.fn->calls.get(pn) : nullptr, "no dispatch plan produced its result");
    emit_salvage_trap(ctx, "no_dispatch_plan_result", dst);
  }
}

static void emit_send_call_impl(EmitCtx &ctx, PNode *pn) {
  if (!pn || !ctx.fn) return;

  // Partial-application closure construction (mirrors cg.cc:688).
  if (pn->lvals.n > 0 && pn->lvals.v[0] && pn->lvals.v[0]->type &&
      pn->lvals.v[0]->type->type_kind == Type_FUN && pn->creates && pn->creates->n > 0) {
    Var *dst_var = pn->lvals.v[0];
    if (!dst_var->live) return;
    llvm::StructType *closure_struct = sym_to_llvm_struct(dst_var->type);
    if (!closure_struct || !closure_struct->isSized()) {
      codegen_fail(pn, "partial-application closure type is unsized");
      return;
    }
    const llvm::DataLayout &DL = TheModule->getDataLayout();
    uint64_t sz = DL.getTypeAllocSize(closure_struct);
    llvm::Value *sz_v = llvm::ConstantInt::get(llvm::Type::getInt64Ty(*TheContext), sz);
    llvm::Value *dst = cg_alloc(sz_v, IFA_ALLOC_PARTIAL,
        cg_get_string(dst_var) ? cg_get_string(dst_var) : "closure");
    put_result(ctx, dst_var, dst);
    unsigned nfields = closure_struct->getNumElements();
    for (int i = 0; i < pn->rvals.n && static_cast<unsigned>(i) < nfields; ++i) {
      if (!pn->rvals.v[i]) continue;
      llvm::Value *val = value_for_var(ctx, pn->rvals.v[i]);
      if (!val) continue;
      llvm::Value *ep = Builder->CreateStructGEP(closure_struct, dst, static_cast<unsigned>(i));
      llvm::Type *ety = closure_struct->getElementType(static_cast<unsigned>(i));
      if (val->getType() != ety) {
        if (val->getType()->isIntegerTy() && ety->isPointerTy())
          val = Builder->CreateIntToPtr(val, ety);
        else if (val->getType()->isPointerTy() && ety->isIntegerTy())
          val = Builder->CreatePtrToInt(val, ety);
        else if (val->getType()->isIntegerTy(1) && ety->isIntegerTy())
          val = Builder->CreateZExt(val, ety);
        else if (val->getType()->isIntegerTy() && ety->isIntegerTy())
          val = Builder->CreateSExtOrTrunc(val, ety);
      }
      Builder->CreateStore(val, ep);
    }
    return;
  }

  Vec<Fun *> *callees = ctx.fn->calls.get(pn);
  if (!callees || !callees->n) {
    // A call FA found no target for: the C backend's
    // `assert(!"runtime error: matching function not found")`. This
    // returned silently, leaving the result unassigned, so whatever read
    // it next declined too (ifa/issues/181: `print(x[0:2])` on a
    // {list, tuple} union). Trap at run time, and give the result a
    // defined value so the code after it still emits.
    if (codegen_makes_unused_closure(pn)) {
      if (pn->lvals[0]->live)
        put_result(ctx, pn->lvals[0], llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext)));
      return;
    }
    codegen_unresolved_send(pn, callees, "the analysis found no target");
    emit_salvage_trap(ctx, "matching_function_not_found", pn->lvals.n ? pn->lvals.v[0] : nullptr);
    return;
  }
  Fun *single_target = get_target_fun_core(pn, ctx.fn);
  Vec<ArityDispatchCase *> arity_cases;
  if (!single_target && callees->n > 1 && poly_dispatch_arity_plan(ctx.fn, pn, callees, arity_cases)) {
    // ifa/185: dispatch on the operands' tuple arity (mirrors cg.cc;
    // poly_dispatch_arity_plan). Tuples have no classtag, so each case
    // tests the length header (u32 at obj-12), after a null test.
    Var *dst_var = pn->lvals.n ? pn->lvals.v[0] : nullptr;
    llvm::Type *res_ty = (dst_var && dst_var->live && dst_var->type) ? sym_to_llvm_type(dst_var->type) : nullptr;
    if (res_ty && res_ty->isVoidTy()) res_ty = nullptr;
    llvm::Function *cur_fn = ctx.llvm_fn;
    llvm::Type *i8 = llvm::Type::getInt8Ty(*TheContext);
    llvm::Type *i32 = llvm::Type::getInt32Ty(*TheContext);
    llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
    llvm::AllocaInst *res_slot = nullptr;
    if (res_ty) {
      llvm::IRBuilder<> tmp(&cur_fn->getEntryBlock(), cur_fn->getEntryBlock().begin());
      res_slot = tmp.CreateAlloca(res_ty, nullptr, "arity.res");
      tmp.CreateStore(llvm::Constant::getNullValue(res_ty), res_slot);
    }
    auto coerce = [&](llvm::Value *v, llvm::Type *t) -> llvm::Value * {
      if (v->getType() == t) return v;
      if (v->getType()->isIntegerTy() && t->isIntegerTy()) return Builder->CreateSExtOrTrunc(v, t);
      if (v->getType()->isPointerTy() && t->isIntegerTy()) return Builder->CreatePtrToInt(v, t);
      if (v->getType()->isIntegerTy() && t->isPointerTy()) return Builder->CreateIntToPtr(v, t);
      return v;
    };
    llvm::BasicBlock *merge_bb = llvm::BasicBlock::Create(*TheContext, "arity.merge", cur_fn);
    for (ArityDispatchCase *c : arity_cases) {
      llvm::BasicBlock *next_bb = nullptr;
      // Each test is its own block, so a length is never read through NULL.
      for (ArityDispatchTest &t : c->tests) {
        llvm::Value *op = value_for_var(ctx, pn->rvals[t.ridx]);
        if (!op || !op->getType()->isPointerTy()) fail("internal error: arity dispatch on a non-pointer operand (ifa/185)");
        if (!next_bb) next_bb = llvm::BasicBlock::Create(*TheContext, "arity.next", cur_fn);
        llvm::BasicBlock *nn_bb = llvm::BasicBlock::Create(*TheContext, "arity.nonnull", cur_fn);
        if (t.arity == -3) {  // a None method: the operand must BE null
          Builder->CreateCondBr(Builder->CreateIsNull(op), nn_bb, next_bb);
          Builder->SetInsertPoint(nn_bb);
          continue;
        }
        Builder->CreateCondBr(Builder->CreateIsNull(op), next_bb, nn_bb);
        Builder->SetInsertPoint(nn_bb);
        if (t.arity == ARITY_CLASSTAG) {  // issues/219: the operand's class tag
          llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
          llvm::Value *tag = Builder->CreateLoad(ptr_ty, op, "argtag");
          llvm::Value *ok = nullptr;
          for (Sym *cls : *t.tags) {
            llvm::Value *eq = Builder->CreateICmpEQ(tag, get_classtag_global(cls), "argtagcmp");
            ok = ok ? Builder->CreateOr(ok, eq) : eq;
          }
          llvm::BasicBlock *tag_bb = llvm::BasicBlock::Create(*TheContext, "argtag.ok", cur_fn);
          Builder->CreateCondBr(ok, tag_bb, next_bb);
          Builder->SetInsertPoint(tag_bb);
        } else if (int m = layout_mask(t.arity)) {
          // ifa/102: the header names one of the kinds in the mask
          llvm::BasicBlock *bit_bb = llvm::BasicBlock::Create(*TheContext, "layout.bit", cur_fn);
          llvm::Value *ok = nullptr;
          auto any = [&](llvm::Value *v) { ok = ok ? Builder->CreateOr(ok, v) : v; };
          if (m & LAYOUT_FIXED_TUPLE) any(emit_tuple_bits_are(op, 0x80000000u, 0x80000000u));
          if (m & LAYOUT_DYNAMIC_TUPLE) any(emit_tuple_bits_are(op, 0x40000000u, 0x40000000u));
          if (m & LAYOUT_LIST) any(emit_tuple_bits_are(op, 0xC0000000u, 0));
          Builder->CreateCondBr(ok, bit_bb, next_bb);
          Builder->SetInsertPoint(bit_bb);
        } else if (t.arity != -1) {
          // fixed-arity bit: set for arity >= 0, clear for "no fixed arity" (-2)
          llvm::BasicBlock *bit_bb = llvm::BasicBlock::Create(*TheContext, "arity.bit", cur_fn);
          llvm::Value *fixed = emit_tuple_is_fixed(op);
          if (t.arity >= 0)
            Builder->CreateCondBr(fixed, bit_bb, next_bb);
          else
            Builder->CreateCondBr(fixed, next_bb, bit_bb);
          Builder->SetInsertPoint(bit_bb);
        }
        if (t.arity >= 0) {
          llvm::Value *len_addr = Builder->CreateGEP(i8, op, llvm::ConstantInt::get(i64, -12), "len_addr");
          llvm::Value *len32 = Builder->CreateLoad(i32, len_addr, "len32");
          llvm::BasicBlock *ok_bb = llvm::BasicBlock::Create(*TheContext, "arity.len", cur_fn);
          Builder->CreateCondBr(Builder->CreateICmpEQ(len32, llvm::ConstantInt::get(i32, t.arity)), ok_bb, next_bb);
          Builder->SetInsertPoint(ok_bb);
        }
      }
      llvm::Function *clf = TheModule->getFunction(c->fun->cg_string);
      if (!clf) fail("internal error: arity dispatch target has no function (ifa/185)");
      llvm::FunctionType *clft = clf->getFunctionType();
      std::vector<llvm::Value *> cargs;
      unsigned cai = 0;
      MPosition cargp;
      cargp.push(1);
      for (int pi = 0; pi < c->fun->sym->has.n + 2; pi++) {
        MPosition *cp = cannonicalize_mposition(cargp);
        cargp.inc();
        Var *av = c->fun->args.get(cp);
        if (!av || !av->live) continue;
        if (av->type && av->type->is_fun) continue;
        if (cai >= clft->getNumParams()) break;
        int i = (int)Position2int(cp->pos[0]) - 1;
        llvm::Value *aval = (i >= 0 && i < pn->rvals.n) ? value_for_var(ctx, pn->rvals[i]) : nullptr;
        if (!aval) fail("internal error: arity dispatch has no value for an argument (ifa/185)");
        cargs.push_back(coerce(aval, clft->getParamType(cai++)));
      }
      llvm::Value *callv = Builder->CreateCall(clf, cargs);
      if (res_slot && !callv->getType()->isVoidTy()) {
        llvm::Value *cres = slot_store_cast(callv, res_ty);  // ifa/228
        if (cres->getType() == res_ty) Builder->CreateStore(cres, res_slot);
      }
      Builder->CreateBr(merge_bb);
      if (!next_bb) break;  // an untested case is the last (the planner ensures it)
      Builder->SetInsertPoint(next_bb);
    }
    if (arity_cases.last()->tests.n) {
      // No case matched: FA proved this unreachable; trap like the C
      // backend's assert.
      cg_trap_census("llvm", "arity_dispatch:_no_branch_matched", ctx.fn);
      llvm::Function *trap = get_intrinsic_decl(llvm::Intrinsic::trap);
      Builder->CreateCall(trap);
      Builder->CreateUnreachable();
    }
    Builder->SetInsertPoint(merge_bb);
    if (dst_var && res_slot) put_result(ctx, dst_var, Builder->CreateLoad(res_ty, res_slot, "arity.val"));
    return;
  }
  if (!single_target && callees->n > 1) {
    // ifa/issues/030 classtag dispatch (mirrors cg.cc's
    // emit_send_call polymorphic branch). Group candidates by
    // receiver class; branch on the instance's classtag (slot 0);
    // each class branch calls through THAT class's own stored
    // method pointer, so per-creation-site clones keep working.
    Vec<Sym *> classes;
    Vec<int> slots;
    Vec<Fun *> class_funs;  // candidate Fun bound at that slot (issues/025 kanoodle, C-backend
                             // sibling of this bug: needed to pass this branch's OWN non-receiver
                             // arguments -- see emission below)
    Vec<int> class_recv_ridx;  // ... and the call-site rval index of ITS receiver operand, to
                                // skip self (already passed as `recv`) when routing the rest
    Fun *nil_fn = nullptr;  // nil-receiver candidate (None method on a nil|record union)
    Var *recv_var = nullptr;  // issues/048: the Var `recv` came from, for the scalar guard
    // ifa/issues/088: a candidate whose receiver formal resolves to a
    // type with no runtime classtag at all -- list/tuple/int/float/
    // bool, the same five ifa-core-registered primitive types
    // issues/091 root-caused for constructor synthesis (never
    // Type_RECORD, so cg_has_classtag structurally rejects them no
    // matter what method they respond to). Not eligible for
    // classtag/nil-receiver/carrier-direct/plains[] (a method-
    // selector call site, not a bare-value one) -- but if it's the
    // ONLY candidate left unclassified once every other bucket has
    // had its turn, it must be correct: there is nothing else for it
    // to be confused with. Claimed once, like nil_fn; a SECOND
    // unclassifiable candidate is genuine ambiguity this mechanism
    // can't resolve and still falls back to the conservative
    // `ok = false` bail below.
    Fun *default_fn = nullptr;
    // ifa/issues/030(a), 2026-08-06: plain-function value-identity
    // partition, sharing this SAME combined dispatch chain (recv/
    // res_slot/merge_bb) instead of being handled only by the wholly
    // separate "bare callable value" pass below. Before this, that
    // separate pass never even ran when classes.n > 0 (this block
    // returns unconditionally), so a call site mixing a classtag/
    // carrier candidate with a genuine plain function left the plain
    // candidate completely undispatchable here -- brings this
    // backend to parity with cg.cc's long-standing classtag+plain
    // mixing support (mixing was never LLVM-supported at all before
    // this, independent of the closure-carrier case specifically).
    Vec<Fun *> plains;
    Vec<Sym *> plain_classes;  // ... and the class value each arm tests, or null (issues/258)
    bool class_values = false;
    llvm::Value *recv = nullptr;
    // Seed recv from rvals[0] up front for a plain-function-style
    // call site (not a method send, where rvals[0] is the selector
    // symbol) -- mirrors cg.cc's unconditional initial recv_str set
    // so the carrier-direct/plains[] branches below have a shared
    // dispatch operand even when no classtag/nil-receiver candidate
    // ever supplies one.
    if (pn->rvals.n && pn->rvals.v[0] && !pn->rvals.v[0]->sym->is_symbol) {
      recv = value_for_var(ctx, pn->rvals.v[0]);
      recv_var = pn->rvals.v[0];
    }
    // issue 026 pre-pass + classtag/nil-receiver resolution: shared
    // with the C backend (codegen_common.{h,cc}) -- previously
    // independently duplicated here and in cg.cc, independently
    // re-fixed for issue 026. Only this resolution algorithm was ever
    // identical between backends; the emission below is
    // backend-specific.
    Vec<cchar *> directly_owned;
    poly_dispatch_directly_owned(callees, directly_owned);
    bool ok = true;
    for (int fi = 0; fi < callees->n && ok; fi++) {
      Fun *fun_val = (*callees)[fi];
      if (!fun_val || !fun_val->sym) { ok = false; break; }  // a lambda has no name (ifa/200 A3)
      int cv_ridx = -1;
      if (fun_val->cg_string && TheModule->getFunction(fun_val->cg_string) &&
          poly_dispatch_add_class_arms(fun_val, pn, plains, plain_classes, &cv_ridx)) {
        class_values = true;
        if (!recv) {
          recv_var = pn->rvals[cv_ridx];
          recv = value_for_var(ctx, recv_var);
        }
        continue;
      }
      Vec<Sym *> rts;
      Vec<int> rt_slots;
      Vec<int> rt_ridxs;
      poly_dispatch_classtag_targets(fun_val, pn, directly_owned, rts, rt_slots, rt_ridxs);
      for (int ri = 0; ri < rts.n; ri++) {
        if (!recv && rt_ridxs[ri] >= 0 && rt_ridxs[ri] < pn->rvals.n && pn->rvals[rt_ridxs[ri]]) {
          recv = value_for_var(ctx, pn->rvals[rt_ridxs[ri]]);
          recv_var = pn->rvals[rt_ridxs[ri]];
        }
      }
      // ifa/issues/030(a), 2026-08-06: merge into classes[] FIRST,
      // whenever rts.n is nonzero -- mirrors cg.cc's `if (rts.n) {
      // ...; if (added_any) continue; }` shape. The previous version
      // of this function treated `rts.n != 0 but none classtag-
      // eligible` (added_any false) as an immediate `ok = false;
      // break` bail, same as the genuinely-empty-rts.n case -- but
      // for a plain top-level function like add_one,
      // poly_dispatch_classtag_targets can return a NON-empty rts
      // (it scans every formal position, not just self, for a field
      // named after the candidate) whose sole entry simply isn't
      // classtag-eligible. Bailing there discarded the whole call
      // site's classtag progress instead of falling through to try
      // the nil-receiver/carrier/plain-function routes below, which
      // is exactly the shape a mixed classtag+plain-function call
      // site needs.
      bool added_any = false;
      if (rts.n) {
        for (int ri = 0; ri < rts.n; ri++) {
          Sym *rt = rts[ri];
          if (!poly_dispatch_tag_arm(rt)) continue;
          added_any = true;
          bool found = false;
          for (int ci = 0; ci < classes.n; ci++)
            if (cg_tag_family(classes[ci]) == cg_tag_family(rt)) {
              // issues/250: a class attribute holding one of two functions:
              // the class does not tell which.
              if ((slots[ci] == -1 || rt_slots[ri] == -1) && !clones_interchangeable(class_funs[ci], fun_val))
                codegen_fail(pn, "the receiver's class does not decide which of two functions this calls (issues/252)");
              found = true;
              break;
            }
          if (!found) {
            classes.add(rt);
            slots.add(rt_slots[ri]);
            class_funs.add(fun_val);
            class_recv_ridx.add(rt_ridxs[ri]);
          }
        }
        if (added_any) continue;
      }
      // Reached when rts.n == 0, or rts.n != 0 but none of the found
      // targets were classtag-eligible. Try nil-receiver, then
      // carrier-direct, then plain-function value-identity, in that
      // order (mirrors cg.cc's fallback chain).
      {
        // Nil-receiver candidate: a None-class method reached
        // through a nil|record union (`if not self.field:` where the
        // field starts as None). None is a NULL pointer at runtime --
        // no classtag -- so it dispatches via a null test emitted
        // before the tag load (which also makes the tag load
        // null-safe).
        int nil_ridx = -1;
        bool is_nil_recv = poly_dispatch_is_nil_receiver(fun_val, pn, &nil_ridx);
        if (is_nil_recv && !recv && nil_ridx >= 0 && nil_ridx < pn->rvals.n && pn->rvals[nil_ridx]) {
          recv = value_for_var(ctx, pn->rvals[nil_ridx]);
          recv_var = pn->rvals[nil_ridx];
        }
        if (is_nil_recv && !nil_fn && fun_val->cg_string && TheModule->getFunction(fun_val->cg_string)) {
          nil_fn = fun_val;
          continue;
        }
      }
      // ifa/issues/030(a): a closure-carrier candidate (the body of
      // a decorator-synthesized wrapper) has no named method-pointer
      // slot on its own carrier struct, so poly_dispatch_classtag_targets
      // found nothing usable for it above -- mirrors cg.cc's identical
      // detection. Does fun_val's own first live formal resolve to
      // the synthesized closure-carrier record type (name
      // "__closure__", reserved -- no user class can be named
      // that)? If so, dispatch by classtag compare and call fun_val
      // directly: it IS the statically-known implementation for
      // this tag, no stored slot needed.
      {
        int carrier_ridx = -1;
        Sym *carrier_recv = poly_dispatch_closure_carrier(fun_val, &carrier_ridx);
        if (carrier_recv && fun_val->cg_string && TheModule->getFunction(fun_val->cg_string)) {
          if (!recv && carrier_ridx >= 0 && carrier_ridx < pn->rvals.n && pn->rvals[carrier_ridx]) {
            recv = value_for_var(ctx, pn->rvals[carrier_ridx]);
            recv_var = pn->rvals[carrier_ridx];
          }
          // All carriers are currently named "__closure__": a SECOND,
          // DISTINCT carrier Sym reaching this same dispatch site
          // would collide on that name and be indistinguishable from
          // the first at the tag compare below. Degrade to the
          // shared fallthrough trap (ok = false) rather than silently
          // mis-dispatch -- same conservative convention cg.cc uses.
          bool same = false, collide = false;
          for (int ci = 0; ci < classes.n; ci++) {
            if (classes[ci] == carrier_recv) { same = true; break; }
            if (cg_tag_family(classes[ci]) == cg_tag_family(carrier_recv)) { collide = true; break; }
          }
          if (collide) { ok = false; break; }
          if (!same) {
            classes.add(carrier_recv);
            slots.add(-1);  // sentinel: direct call, no stored-slot indirection
            class_funs.add(fun_val);
            class_recv_ridx.add(carrier_ridx);
          }
          continue;
        }
      }
      // Plain-function value-identity fallback (mirrors cg.cc's
      // plains[]): only usable at a plain-function-style call site
      // (rvals[0] is the dispatch value itself, not a method
      // selector symbol -- same shape recv was seeded from above).
      if (fun_val->cg_string && TheModule->getFunction(fun_val->cg_string) && pn->rvals.n && pn->rvals.v[0] &&
          !pn->rvals.v[0]->sym->is_symbol) {
        plains.add(fun_val);
        plain_classes.add(nullptr);
        continue;
      }
      // ifa/issues/088: last resort before bailing -- see default_fn's
      // declaration comment above. A REAL compatibility check is
      // required here, not just "has a real LLVM function": unlike
      // nil_fn/classtag/carrier-direct, nothing upstream already
      // confirmed fun_val's formals correspond to THIS call site's
      // rvals by position -- first version of this fix skipped this
      // and claimed whatever candidate came last, regardless of
      // signature, which silently mispaired an unrelated candidate at
      // a DIFFERENT call site sharing the same PNode-visit shape
      // (adatron.py: a `double`-formal candidate got called with a
      // `ptr` argument, caught only by the LLVM verifier rejecting
      // the mismatched .ll -- confirmed via full shedskin-corpus
      // before/after sweep, not by test_pyc.py, which didn't happen
      // to exercise this shape). Mirrors cg.cc's OWN identical
      // pre-check for its `directs[]` route (~line 1666): every live,
      // non-fun formal must have an in-range rval whose declared type
      // is compatible (identical, or both integer, or pointer<->
      // integer -- the same coercions emit_direct_call itself
      // performs; anything else, e.g. float vs pointer, is a genuine
      // signature mismatch, not a representable argument).
      if (fun_val->cg_string && TheModule->getFunction(fun_val->cg_string)) {
        if (!default_fn) {
          bool compat = true;
          MPosition dcargp;
          dcargp.push(1);
          for (int dpi = 0; dpi < fun_val->sym->has.n + 2 && compat; dpi++) {
            MPosition *dcp = cannonicalize_mposition(dcargp);
            dcargp.inc();
            Var *dav = fun_val->args.get(dcp);
            if (!dav || !dav->live) continue;
            if (dav->type && dav->type->is_fun) continue;
            int di = (int)Position2int(dcp->pos[0]) - 1;
            if (di < 0 || di >= pn->rvals.n || !pn->rvals.v[di] || !pn->rvals.v[di]->type) { compat = false; break; }
            llvm::Type *dft = sym_to_llvm_type(dav->type);
            llvm::Type *dat = sym_to_llvm_type(pn->rvals.v[di]->type);
            if (!dft || !dat) { compat = false; break; }
            if (dft == dat) continue;
            // issues/048: a {None, S} actual reaches this arm only when it is not None.
            if (is_nil_scalar_llvm_type(dat) && (dft->isIntegerTy() || dft->isFloatingPointTy())) continue;
            bool both_int = dft->isIntegerTy() && dat->isIntegerTy();
            bool int_ptr = (dft->isIntegerTy() && dat->isPointerTy()) || (dft->isPointerTy() && dat->isIntegerTy());
            if (!both_int && !int_ptr) { compat = false; break; }
          }
          if (compat) {
            default_fn = fun_val;
            continue;
          }
        } else if (identical_c_signature(default_fn, fun_val) && clones_interchangeable(default_fn, fun_val)) {
          continue;
        }
      }
      ok = false;
      break;
    }
    Var *dst_var = pn->lvals.n ? pn->lvals.v[0] : nullptr;
    llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
    llvm::Type *res_ty = (dst_var && dst_var->type) ? sym_to_llvm_type(dst_var->type) : nullptr;
    if (res_ty && res_ty->isVoidTy()) res_ty = nullptr;
    llvm::Function *cur_fn = ctx.llvm_fn;
    // ifa/issues/088: previously required classes.n > 0 -- so a pure
    // nil_fn/default_fn dispatch (no real classtag-bearing candidate
    // at all, e.g. None|list) never entered this whole mechanism,
    // silently skipping straight to the "bare callable value"
    // extension below (which doesn't apply to a method-selector call
    // site either) with nothing ever computed for the result. `recv`
    // is still required: it's only ever populated via the classtag
    // rts loop or the nil-receiver check above, so this still can't
    // (and shouldn't) fire for a default_fn claimed with neither of
    // those -- see default_fn's declaration comment for why that
    // narrower case is deliberately left alone.
    // issues/048: a null test cannot tell None from 0 / 0.0 / False.
    // The nil branch below is `icmp eq ptr %recv, null`, and a scalar
    // member of the union reaches it through inttoptr -- `inttoptr
    // (i64 0)` IS null, so zero silently takes the None branch:
    //
    //   v.a = 0 ; print(v.a)   ->  None      (CPython: 0)
    //   v.a = 0.0 ; print(v.a) ->  None      (CPython: 0.0)
    //
    // which is issues/052. The C backend already declines to emit this
    // (cg.cc, "A nil test on a SCALAR-typed operand can't distinguish
    // None from 0/0.0/False"); refusing is strictly better than a
    // wrong answer, so refuse here too, and say why at compile time
    // rather than deferring to a runtime abort.
    //
    // EXCEPTION, same as the C backend's: the truthiness selectors,
    // where None and zero give the SAME answer (both falsy) so the
    // conflation is semantically invisible -- `if f():` on a function
    // whose fall-through implicitly returns None is genetic2's shape.
    // ifa/121: an arm whose slot may hold a different clone than this site
    // chose calls the site's clone directly (mirrors cg.cc).
    if (ok) apply_dispatch_arm_plans(pn, callees, classes, slots, class_funs);
    if (ok && nil_fn && recv_var) {
      cchar *sel = nullptr;
      if (Sym *scalar_member = poly_dispatch_nil_scalar_receiver(pn, nullptr, recv_var, &sel))
        codegen_fail(pn, "'%s' on a {None, %s} union has no representation: a null test cannot "
                         "distinguish None from 0/0.0/False (issues/048)",
                     sel ? sel : "call", scalar_member->name ? scalar_member->name : "scalar");
    }
    if (ok && (classes.n || nil_fn || default_fn || class_values) && recv) {
      {  // ifa/206: what this site calls directly; the rest go through the slot
        Vec<Fun *> direct;
        if (nil_fn) direct.add(nil_fn);
        if (default_fn) direct.add(default_fn);
        for (int ci = 0; ci < classes.n; ci++)
          if (slots[ci] == -1) direct.add(class_funs[ci]);
        for (Fun *fv : plains) direct.add(fv);
        cg_note_dispatch_site(pn, direct);
      }
      {  // ifa/102 step 3: every member of the receiver's union has an arm (as cg.cc)
        bool nil_unclaimed = false;
        Vec<Sym *> unclaimed;
        poly_dispatch_coverage(pn, recv_var, nil_fn, classes, plains, plain_classes, default_fn, &nil_unclaimed, unclaimed);
        if (unclaimed.n) poly_dispatch_refuse_unclaimed(pn, poly_dispatch_selector(pn, callees), unclaimed);
        // None has no such method: CPython's AttributeError, raised before
        // the classtag load below dereferences it (ifa/165).
        if (nil_unclaimed) ::emit_none_check(ctx, recv_var, poly_dispatch_selector(pn, callees));
      }
      llvm::BasicBlock *merge_bb = llvm::BasicBlock::Create(*TheContext, "poly.merge", cur_fn);
      llvm::AllocaInst *res_slot = nullptr;
      if (res_ty) {
        llvm::IRBuilder<> tmp(&cur_fn->getEntryBlock(), cur_fn->getEntryBlock().begin());
        res_slot = tmp.CreateAlloca(res_ty, nullptr, "poly.res");
        tmp.CreateStore(llvm::Constant::getNullValue(res_ty), res_slot);
      }
      // ifa/issues/030(a): shared emission for a candidate that's
      // statically known once its branch is selected -- a
      // carrier-direct classes[] entry (slots[ci] == -1) or a
      // plains[] value-identity candidate. Unlike the classtag
      // slot-indirect route just below, no vtable-slot GEP/load is
      // needed: `cfun` IS the callee, so every live formal (including
      // self, if any) is just an ordinary positional argument routed
      // from the call-site rvals.
      // ifa/228: an arm's callee returns its OWN type; the result slot has
      // the union's. `{None, int64}` is a two-word struct where one arm
      // returns a pointer and another an int64.
      auto store_result = [&](llvm::Value *callv) {
        if (!res_slot || callv->getType()->isVoidTy()) return;
        llvm::Value *cres = slot_store_cast(callv, res_ty);
        if (cres->getType() == res_ty) Builder->CreateStore(cres, res_slot);
      };
      auto emit_direct_call = [&](Fun *cfun, Sym *cls = nullptr) {
        int carrier_slot = cls ? cg_class_value_carrier_slot(cfun, pn, cls) : -1;
        llvm::Function *clf = TheModule->getFunction(cfun->cg_string);
        if (!clf) return;
        std::vector<llvm::Value *> cargs;
        llvm::FunctionType *clft = clf->getFunctionType();
        bool cargs_ok = true;
        unsigned cai = 0;
        MPosition cargp;
        cargp.push(1);
        for (int pi = 0; pi < cfun->sym->has.n + 2 && cargs_ok; pi++) {
          MPosition *cp = cannonicalize_mposition(cargp);
          cargp.inc();
          Var *av = cfun->args.get(cp);
          if (!av || !av->live) continue;
          if (av->type && av->type->is_fun) continue;
          if (cai >= clft->getNumParams()) break;
          int i = (int)Position2int(cp->pos[0]) - 1;
          if (i < 0 || i >= pn->rvals.n) { cargs_ok = false; break; }
          llvm::Value *aval;
          if (!i && carrier_slot >= 0) {  // issues/251: the receiver holds the function's captured variables
            if (!llvm_member_exists(cls, carrier_slot))
              codegen_fail(pn, "e%d of '%s' is read by a call no read was planned for (issues/251)", carrier_slot,
                           cls->name ? cls->name : "?");
            aval = Builder->CreateLoad(
                ptr_ty, Builder->CreateStructGEP(sym_to_llvm_struct(cls), recv, llvm_fld(cls, carrier_slot)), "carrier");
          } else
            aval = value_for_var(ctx, pn->rvals[i]);
          if (!aval) { cargs_ok = false; break; }
          llvm::Type *pt = clft->getParamType(cai);
          if (llvm::Value *a = nil_scalar_adapt(aval, pt)) aval = a;  // issues/048
          if (aval->getType() != pt) {
            if (aval->getType()->isIntegerTy() && pt->isIntegerTy())
              aval = Builder->CreateSExtOrTrunc(aval, pt);
            else if (aval->getType()->isPointerTy() && pt->isIntegerTy())
              aval = Builder->CreatePtrToInt(aval, pt);
            else if (aval->getType()->isIntegerTy() && pt->isPointerTy())
              aval = Builder->CreateIntToPtr(aval, pt);
          }
          cargs.push_back(aval);
          cai++;
        }
        if (!cargs_ok) return;
        store_result(Builder->CreateCall(clf, cargs));
      };
      if (nil_fn) {
        // Null test first: selects the None method and keeps the
        // classtag load below null-safe.
        llvm::Function *nlf = TheModule->getFunction(nil_fn->cg_string);
        llvm::BasicBlock *nil_bb = llvm::BasicBlock::Create(*TheContext, "poly.nil", cur_fn);
        llvm::BasicBlock *nonnull_bb = llvm::BasicBlock::Create(*TheContext, "poly.nonnull", cur_fn);
        // issues/048: a {None, S} receiver is None by its flag.
        llvm::Value *isnull =
            is_nil_scalar_llvm_type(recv->getType())
                ? Builder->CreateICmpNE(Builder->CreateExtractValue(recv, 1), Builder->getInt8(0), "nilcmp")
                : Builder->CreateICmpEQ(recv, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptr_ty)),
                                        "nilcmp");
        Builder->CreateCondBr(isnull, nil_bb, nonnull_bb);
        Builder->SetInsertPoint(nil_bb);
        // Route live non-fun formals from the call-site rvals
        // (None methods usually ignore self, so this is often empty).
        std::vector<llvm::Value *> nargs;
        llvm::FunctionType *nft = nlf->getFunctionType();
        unsigned nai = 0;
        MPosition nargp;
        nargp.push(1);
        for (int pi = 0; pi < nil_fn->sym->has.n + 2; pi++) {
          MPosition *cp = cannonicalize_mposition(nargp);
          nargp.inc();
          Var *av = nil_fn->args.get(cp);
          if (!av || !av->live) continue;
          if (av->type && av->type->is_fun) continue;
          if (nai >= nft->getNumParams()) break;
          int i = (int)Position2int(cp->pos[0]) - 1;
          if (i < 0 || i >= pn->rvals.n) break;
          llvm::Value *aval = value_for_var(ctx, pn->rvals[i]);
          if (!aval) break;
          llvm::Type *pt = nft->getParamType(nai);
          // issues/048: on this arm a {None, S} operand is None.
          if (is_nil_scalar_llvm_type(aval->getType()) && pt->isPointerTy())
            aval = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(pt));
          if (aval->getType() != pt) {
            if (aval->getType()->isIntegerTy() && pt->isIntegerTy())
              aval = Builder->CreateSExtOrTrunc(aval, pt);
            else if (aval->getType()->isPointerTy() && pt->isIntegerTy())
              aval = Builder->CreatePtrToInt(aval, pt);
            else if (aval->getType()->isIntegerTy() && pt->isPointerTy())
              aval = Builder->CreateIntToPtr(aval, pt);
          }
          nargs.push_back(aval);
          nai++;
        }
        if (nargs.size() == nft->getNumParams()) {
          store_result(Builder->CreateCall(nlf, nargs));
        }
        Builder->CreateBr(merge_bb);
        Builder->SetInsertPoint(nonnull_bb);
      }
      // Check plain function-pointer identities BEFORE loading the classtag:
      // a plain function address lives in .text, not a heap record.
      for (int pi = 0; pi < plains.n; pi++) {
        Fun *pfun = plains[pi];
        llvm::Function *plf = TheModule->getFunction(pfun->cg_string);
        if (!plf) continue;
        llvm::BasicBlock *phit_bb = llvm::BasicBlock::Create(*TheContext, "poly.phit", cur_fn);
        llvm::BasicBlock *pnext_bb = llvm::BasicBlock::Create(*TheContext, "poly.pnext", cur_fn);
        Sym *cls = plain_classes[pi];
        llvm::Value *id = !cls                     ? fun_identity_token(cg_value_fun(pfun)->sym)
                          : cg_class_value_of(cls) ? (llvm::Value *)get_class_object_global(cls)
                                                   : builtin_class_constant(cg_builtin_class_id_of(cls));  // issues/270
        llvm::Value *pcmp = Builder->CreateICmpEQ(recv, id, "fncmp");
        Builder->CreateCondBr(pcmp, phit_bb, pnext_bb);
        Builder->SetInsertPoint(phit_bb);
        emit_direct_call(pfun);
        Builder->CreateBr(merge_bb);
        Builder->SetInsertPoint(pnext_bb);
      }
      // Load the instance's classtag (slot 0 of any tagged struct).
      llvm::Value *tag = classes.n ? Builder->CreateLoad(ptr_ty, recv, "classtag") : nullptr;
      for (int ci = 0; ci < classes.n; ci++) {
        llvm::BasicBlock *hit_bb = llvm::BasicBlock::Create(*TheContext, "poly.hit", cur_fn);
        llvm::BasicBlock *next_bb = llvm::BasicBlock::Create(*TheContext, "poly.next", cur_fn);
        llvm::Value *cmp = nullptr;
        {
          Vec<Sym *> ms;
          dispatch_arm_tag_members(pn, classes[ci], ms);  // ifa/206: a split family's every tag
          for (Sym *m : ms) {
            llvm::Value *c = Builder->CreateICmpEQ(tag, get_classtag_global(m), "tagcmp");
            cmp = cmp ? Builder->CreateOr(cmp, c) : c;
          }
        }
        Builder->CreateCondBr(cmp, hit_bb, next_bb);
        Builder->SetInsertPoint(hit_bb);
        if (slots[ci] == -1) {
          // ifa/issues/030(a): carrier-dispatched candidate --
          // class_funs[ci] is the statically-known implementation
          // for this tag (a closure-carrier struct has no named
          // method-pointer slot to indirect through -- see the
          // detection above); call it directly instead of the
          // slot-indirect emission below.
          int carrier_slot = cg_class_value_carrier_slot(class_funs[ci], pn, classes[ci]);
          if (carrier_slot >= 0 && ci < class_recv_ridx.n && class_recv_ridx[ci] >= 0 &&
              class_recv_ridx[ci] < pn->rvals.n &&
              pn->rvals[class_recv_ridx[ci]])
            cg_note_arm_cast(classes[ci], pn->rvals[class_recv_ridx[ci]]->type, carrier_slot);
          emit_direct_call(class_funs[ci], classes[ci]);
          Builder->CreateBr(merge_bb);
          Builder->SetInsertPoint(next_bb);
          continue;
        }
        // ifa/200 A1: the receiver is read through classes[ci]'s layout at
        // the method slot -- the obligation cg.cc records at its tag arm.
        if (class_recv_ridx[ci] >= 0 && class_recv_ridx[ci] < pn->rvals.n && pn->rvals[class_recv_ridx[ci]])
          cg_note_arm_cast(classes[ci], pn->rvals[class_recv_ridx[ci]]->type, slots[ci]);
        llvm::StructType *st = sym_to_llvm_struct(classes[ci]);
        // ifa/201: cg_elide_unread_slots counted this read from the same
        // plan, so the slot exists. If the two ever disagree, refuse.
        if (!llvm_member_exists(classes[ci], slots[ci]))
          codegen_fail(pn, "dispatch through method slot e%d of '%s', which no read was planned for (ifa/201)",
                       slots[ci], classes[ci]->name ? classes[ci]->name : "?");
        llvm::Value *slot_gep = Builder->CreateStructGEP(st, recv, llvm_fld(classes[ci], slots[ci]));
        llvm::Value *fnptr = Builder->CreateLoad(ptr_ty, slot_gep, "methodptr");
        // issues/025 kanoodle (this backend's sibling of the C
        // backend's same-day fix): this used to hardcode a
        // single-`ptr_ty` (self only) function type and call with
        // just `{recv}`, silently dropping every other live formal
        // (e.g. Omino.translate's `v`) -- LLVM's CreateCall enforces
        // the callee's arg count against the FunctionType given here,
        // so unlike the C backend's printf-emitted cast this doesn't
        // even need mismatched-arity UB to go unnoticed: the callee
        // simply reads uninitialized/garbage registers for the
        // missing params at the ABI level. Build both the function
        // type and the argument list from class_funs[ci]'s OWN
        // positional_arg_positions, mirroring the nil_fn routing
        // above -- self is already `recv`/`ptr_ty` (skipped by
        // rval-index, matching class_recv_ridx[ci]) since the
        // opaque vtable-slot load has no concrete receiver type to
        // read a signature from.
        Fun *cfun = class_funs[ci];
        std::vector<llvm::Type *> param_tys = {ptr_ty};
        std::vector<llvm::Value *> cargs = {recv};
        MPosition cargp;
        cargp.push(1);
        for (int pi = 0; pi < cfun->sym->has.n + 2; pi++) {
          MPosition *cp = cannonicalize_mposition(cargp);
          cargp.inc();
          Var *av = cfun->args.get(cp);
          if (!av || !av->live) continue;
          if (av->type && av->type->is_fun) continue;
          int i = (int)Position2int(cp->pos[0]) - 1;
          if (i < 0 || i >= pn->rvals.n || i == class_recv_ridx[ci]) continue;
          llvm::Value *cval = value_for_var(ctx, pn->rvals[i]);
          if (!cval) continue;
          llvm::Type *pt = sym_to_llvm_type(av->type);
          if (!pt) continue;
          if (cval->getType() != pt) {
            if (cval->getType()->isIntegerTy() && pt->isIntegerTy())
              cval = Builder->CreateSExtOrTrunc(cval, pt);
            else if (cval->getType()->isPointerTy() && pt->isIntegerTy())
              cval = Builder->CreatePtrToInt(cval, pt);
            else if (cval->getType()->isIntegerTy() && pt->isPointerTy())
              cval = Builder->CreateIntToPtr(cval, pt);
          }
          param_tys.push_back(pt);
          cargs.push_back(cval);
        }
        llvm::Function *cllf = cfun->cg_string ? TheModule->getFunction(cfun->cg_string) : nullptr;
        llvm::Type *cret = cllf ? cllf->getReturnType() : res_ty ? res_ty : llvm::Type::getVoidTy(*TheContext);
        llvm::FunctionType *fty = llvm::FunctionType::get(cret, param_tys, false);
        store_result(Builder->CreateCall(fty, fnptr, cargs));
        Builder->CreateBr(merge_bb);
        Builder->SetInsertPoint(next_bb);
      }
      // ifa/issues/030(a): plain-function value-identity partition,
      // sharing this same combined dispatch chain (see the plains[]
      // comment at its declaration above for why this can't just be
      // Fallthrough (unknown tag / no plains[] match): call
      // default_fn unconditionally if one was claimed (ifa/issues/088
      // -- see its declaration comment: the only candidate left once
      // nil/classtag/carrier/plains have all had their turn, so
      // nothing else could be the answer here).
      // ifa/102 step 3: with no default candidate, the fall-through is the
      // C backend's "polymorphic dispatch: no branch matched" trap. The
      // coverage check above proved every receiver type has an arm.
      if (default_fn)
        emit_direct_call(default_fn);
      else
        emit_salvage_trap(ctx, "poly_no_branch_matched");
      Builder->CreateBr(merge_bb);
      Builder->SetInsertPoint(merge_bb);
      if (dst_var && res_slot) {
        llvm::Value *res = Builder->CreateLoad(res_ty, res_slot, "poly.val");
        put_result(ctx, dst_var, res);
      }
      return;
    }
    // ifa/issues/030 "bare callable value" extension (issue 007's
    // shape; mirrors cg.cc's emit_send_call): no receiver object to
    // read a classtag from -- the callable ITSELF is the polymorphic
    // value. Raw function values are function addresses, so dispatch
    // by VALUE IDENTITY with a direct call per candidate.
    Var *v0 = pn->rvals.v[0];
    if (!v0 || !v0->sym || v0->sym->is_symbol) return;
    {  // issues/258: a class is no function's address
      Vec<Sym *> unclaimed;
      if (v0->type && v0->type->type_kind == Type_SUM)
        for (Sym *m : v0->type->has)
          if (m && m->is_meta_type) unclaimed.add(m);
      if (unclaimed.n) poly_dispatch_refuse_unclaimed(pn, poly_dispatch_selector(pn, callees), unclaimed);
    }
    llvm::Value *fv0 = value_for_var(ctx, v0);
    // Issue 036: a callable that is a compile-time function
    // constant (sym->fun) has no runtime slot in the LLVM world
    // (fun-typed values are excluded from signatures and storage),
    // so value_for_var returns nothing and this send used to be
    // DROPPED — expr_evaluator's recursive calls vanished from the
    // clones whose callable resolved to a constant, leaving their
    // l/r slots uninitialized (returned 0). Use the function's own
    // address as the identity operand instead; the icmp chain below
    // then folds statically, mirroring the C backend's cg-string
    // comparison chain.
    if ((!fv0 || !fv0->getType()->isPointerTy()) && v0->sym->fun && v0->sym->fun->cg_string)
      fv0 = fun_identity_token(v0->sym);
    if (!fv0 || !fv0->getType()->isPointerTy()) return;
    // A value that may be a closure of one of several functions (a SUM of
    // closure types, e.g. one record field holding either): a closure is a
    // struct, its function in slot 0 and its captures after, so the
    // identity is slot 0 and a candidate's captures come from its own
    // closure type's struct. The SUM may also hold plain functions (a
    // lambda that captures nothing), whose value is their address: those
    // are compared first, by the value itself, and only a value none of
    // them is can be a closure whose slot 0 is read (a closure is a heap
    // struct, never a function's address).
    std::vector<Sym *> clo_types;
    if (v0->type && v0->type->type_kind == Type_SUM) {
      for (Sym *m : v0->type->has) {
        if (m && m->type_kind == Type_FUN && !m->fun && m->has.n) clo_types.push_back(m);
        else if (m && m->fun) continue;  // a plain function (its symbol, or its type)
        else if (m != sym_nil_type) { clo_types.clear(); break; }
      }
    }
    llvm::Value *clo_ptr = clo_types.empty() ? nullptr : fv0;
    llvm::Value *clo_fn = nullptr;  // slot 0, loaded before the first closure candidate
    auto closure_type_of = [&](Fun *fv) -> Sym * {
      for (Sym *ct : clo_types) {
        Sym *h0 = ct->has[0];
        if (h0 && (h0 == fv->sym || h0->fun == fv || (h0->type && h0->type->fun == fv))) return ct;
      }
      return nullptr;
    };
    // Plain candidates first, then closures (see above).
    std::vector<llvm::Function *> cands;
    std::vector<Fun *> order;
    Vec<Fun *> by_value;
    for (int pass = 0; pass < 2; pass++) {
      for (int fi = 0; fi < callees->n; fi++) {
        Fun *fv = (*callees)[fi];
        if (!fv || !fv->cg_string) return;
        bool is_clo = clo_ptr && closure_type_of(fv);
        if (is_clo != (pass == 1)) continue;
        llvm::Function *lf = TheModule->getFunction(fv->cg_string);
        if (!lf) return;
        cands.push_back(lf);
        order.push_back(fv);
        if (!is_clo) by_value.add(fv);
      }
    }
    poly_dispatch_refuse_one_value(pn, by_value, nullptr);  // issues/276
    llvm::BasicBlock *fmerge_bb = llvm::BasicBlock::Create(*TheContext, "fnid.merge", cur_fn);
    llvm::AllocaInst *fres_slot = nullptr;
    if (res_ty) {
      llvm::IRBuilder<> tmp(&cur_fn->getEntryBlock(), cur_fn->getEntryBlock().begin());
      fres_slot = tmp.CreateAlloca(res_ty, nullptr, "fnid.res");
      tmp.CreateStore(llvm::Constant::getNullValue(res_ty), fres_slot);
    }
    for (size_t fi = 0; fi < order.size(); fi++) {
      Fun *fv = order[fi];
      llvm::Function *lf = cands[fi];
      Sym *ct = clo_ptr ? closure_type_of(fv) : nullptr;
      if (ct && !clo_fn) clo_fn = Builder->CreateLoad(llvm::PointerType::getUnqual(*TheContext), clo_ptr, "clo_fn");
      llvm::BasicBlock *hit_bb = llvm::BasicBlock::Create(*TheContext, "fnid.hit", cur_fn);
      llvm::BasicBlock *next_bb = llvm::BasicBlock::Create(*TheContext, "fnid.next", cur_fn);
      // A function has one value whatever its clones (cg_value_fun).
      llvm::Value *id = ct ? nullptr : fun_identity_token(cg_value_fun(fv)->sym);
      llvm::Value *cmp = Builder->CreateICmpEQ(ct ? clo_fn : fv0, id && id->getType()->isPointerTy() ? id : lf, "fncmp");
      Builder->CreateCondBr(cmp, hit_bb, next_bb);
      Builder->SetInsertPoint(hit_bb);
      // Route live formals from the call-site rvals, coercing to
      // the callee's declared param types.
      std::vector<llvm::Value *> args;
      llvm::FunctionType *lft = lf->getFunctionType();
      bool args_ok = true;
      unsigned ai = 0;
      MPosition argp;
      argp.push(1);
      for (int pi = 0; pi < fv->sym->has.n + 2 && args_ok; pi++) {
        MPosition *cp = cannonicalize_mposition(argp);
        argp.inc();
        Var *av = fv->args.get(cp);
        if (!av || !av->live) continue;
        // Fun-typed formals are excluded from LLVM signatures
        // (mirrors build_fun_signature / the single-target path).
        if (av->type && av->type->is_fun) continue;
        if (ai >= lft->getNumParams()) break;
        int i = (int)Position2int(cp->pos[0]) - 1;
        llvm::Value *aval = nullptr;
        if (ct) {
          // A closure's captures are its slots; the call's arguments follow.
          if (i < ct->has.n) {
            llvm::StructType *cst = sym_to_llvm_struct(ct);
            if (!cst || i < 0 || i >= (int)cst->getNumElements()) { args_ok = false; break; }
            aval = Builder->CreateLoad(cst->getElementType(i), Builder->CreateStructGEP(cst, clo_ptr, i), "clo_arg");
          } else {
            i -= ct->has.n - 1;
          }
        }
        if (!aval && (i < 0 || i >= pn->rvals.n)) { args_ok = false; break; }
        if (!aval) aval = value_for_var(ctx, pn->rvals[i]);
        if (!aval) { args_ok = false; break; }
        if (ai < lft->getNumParams()) {
          llvm::Type *pt = lft->getParamType(ai);
          if (aval->getType() != pt) {
            if (aval->getType()->isIntegerTy() && pt->isIntegerTy())
              aval = Builder->CreateSExtOrTrunc(aval, pt);
            else if (aval->getType()->isPointerTy() && pt->isIntegerTy())
              aval = Builder->CreatePtrToInt(aval, pt);
            else if (aval->getType()->isIntegerTy() && pt->isPointerTy())
              aval = Builder->CreateIntToPtr(aval, pt);
          }
        }
        args.push_back(aval);
        ai++;
      }
      if (args_ok) {
        llvm::Value *callv = Builder->CreateCall(lf, args);
        if (fres_slot && !callv->getType()->isVoidTy()) {
          llvm::Value *cv = callv;
          if (cv->getType() != res_ty) {
            if (cv->getType()->isIntegerTy() && res_ty->isIntegerTy())
              cv = Builder->CreateSExtOrTrunc(cv, res_ty);
            else if (cv->getType()->isPointerTy() && res_ty->isIntegerTy())
              cv = Builder->CreatePtrToInt(cv, res_ty);
            else if (cv->getType()->isIntegerTy() && res_ty->isPointerTy())
              cv = Builder->CreateIntToPtr(cv, res_ty);
          }
          Builder->CreateStore(cv, fres_slot);
        }
      } else {
        // ifa/200 A3: this arm used to branch to the merge without
        // calling anything, so the call read as the slot's zero.
        codegen_unresolved_send(pn, callees, "a candidate's formals do not match the call's operands");
        emit_salvage_trap(ctx, "fnid_args_mismatch");
      }
      Builder->CreateBr(fmerge_bb);
      Builder->SetInsertPoint(next_bb);
    }
    // ifa/200 A3: no candidate's address matched. This fell through to
    // the merge, so the call silently produced 0 (a capturing lambda
    // dispatched against a plain function printed 0 for 13); the C
    // backend's "polymorphic dispatch: no branch matched" trap.
    emit_salvage_trap(ctx, "poly_no_branch_matched");
    Builder->CreateBr(fmerge_bb);
    Builder->SetInsertPoint(fmerge_bb);
    if (dst_var && fres_slot) {
      llvm::Value *res = Builder->CreateLoad(res_ty, fres_slot, "fnid.val");
      put_result(ctx, dst_var, res);
    }
    return;
  }
  Fun *target = single_target ? single_target : callees->v[0];
  if (!target || !target->cg_string) return;
  llvm::Function *target_fn =
      TheModule->getFunction(target->cg_string);
  if (!target_fn) return;

  // ifa/issues/165: the receiver may be None and None has no such method
  // -- same check cg.cc emits.
  if (int nri = nil_receiver_rval(pn, target); nri >= 0)
    emit_none_check(ctx, pn->rvals[nri], (pn->rvals.n && pn->rvals[0]->sym->is_symbol) ? pn->rvals[0]->sym->name : nullptr);

  // Closure detection: rvals[0] is a closure receiver when
  // its type is Type_FUN with has.n ≥ 2 (closure_fun_type
  // from codegen_common; also looks through a nullable
  // SUM{nil_type, closure} — issues/002 Case B).  Unpack via
  // FIELD_LOAD per closure-struct field that maps to a formal.
  Var *v0 = pn->rvals.n > 0 ? pn->rvals.v[0] : nullptr;
  Sym *v0_closure_type = v0 ? closure_fun_type(v0) : nullptr;
  bool v0_is_closure = v0_closure_type != nullptr;
  llvm::Value *closure = nullptr;
  llvm::StructType *closure_struct = nullptr;
  if (v0_is_closure) {
    closure = value_for_var(ctx, v0);
    closure_struct = sym_to_llvm_struct(v0_closure_type);
  }

  std::vector<llvm::Value *> args;

  // MPosition arg routing.  Walk target->positional_arg_
  // positions in order; for each formal that passes the
  // live + non-fun filter, compute the rval index as
  // `Position2int(p->pos[0]) - 1`.  For closures, indices
  // within the closure's field range emit a FIELD_LOAD
  // unpack; beyond that, shift by `has.n - 1`.
  for (MPosition *p : target->positional_arg_positions) {
    Var *formal = target->args.get(p);
    if (!formal || !formal->live) continue;
    if (formal->type && formal->type->is_fun) continue;
    if (p->pos.n > 1) continue;
    if (p->pos.n == 0) continue;
    int i = (int)Position2int(p->pos.v[0]) - 1;

    if (v0_is_closure) {
      if (i < v0_closure_type->has.n) {
        // Unpack closure field i: GEP + Load.
        if (closure && closure_struct && i >= 0 &&
            i < (int)closure_struct->getNumElements()) {
          llvm::Value *gep =
              Builder->CreateStructGEP(closure_struct, closure, i);
          llvm::Type *field_ty =
              closure_struct->getElementType(i);
          llvm::Value *arg =
              Builder->CreateLoad(field_ty, gep, "clo_arg");
          args.push_back(arg);
        }
        continue;
      } else {
        i -= v0_closure_type->has.n - 1;
      }
    }
    if (i < 0 || i >= pn->rvals.n) continue;
    Var *actual = pn->rvals.v[i];
    if (!actual) continue;
    llvm::Value *val = value_for_var(ctx, actual);
    // ifa/210: a function VALUE passed to a formal the callee keeps (one not
    // typed by a single function, so it is in the signature): its address,
    // as emit_move stores it and value-identity dispatch compares it. A
    // formal typed by the function itself is left out of every signature,
    // so this does not reach it. `CB(f)` stored `f` this way, and passed
    // null (issues/188's callbacks; the same in plain Python).
    if (!val)
      if (Sym *fs = fun_sym_for_var(actual)) val = fun_identity_token(fs);
    if (!val) {
      // ifa/issues/051: an actual with no materialisable value is the
      // DEFAULTED argument of a call that omits it -- `cube_state(s)`
      // against `__init__(self, state, route=None)`. The C backend
      // emits a literal 0 for it (`_CG_f_10530_34(t1, t2, 0)`).
      //
      // This used to `return`, abandoning the ENTIRE call and emitting
      // nothing at all: __new__ allocated the object, memcpy'd the
      // prototype, and never ran __init__. The object kept the
      // prototype's null fields, so `self.state` was NULL, `self.state[:]`
      // produced a zero-length list, and apply_move then stored at
      // element 26 of it -- 208 bytes past a 16-byte allocation, into
      // the neighbouring list's header. The program corrupted the heap
      // and crashed inside GC, with no diagnostic anywhere.
      //
      // Substitute the formal's zero value, matching the C backend.
      // Only when the position is real: falling off the end of the
      // signature is a different bug and still bails.
      unsigned idx = (unsigned)args.size();
      llvm::FunctionType *fty = target_fn->getFunctionType();
      if (idx < fty->getNumParams()) {
        args.push_back(llvm::Constant::getNullValue(fty->getParamType(idx)));
        continue;
      }
      return;
    }
    args.push_back(val);
  }

  // Coerce arg types to match target's declared param types
  // (defensive — opaque ptr casts no-op, int widths get
  // SExtOrTrunc).
  int ai = 0;
  for (llvm::Argument &fp : target_fn->args()) {
    if (ai >= (int)args.size()) break;
    llvm::Type *want = fp.getType();
    llvm::Value *have = args[ai];
    if (llvm::Value *a = nil_scalar_adapt(have, want)) args[ai] = a;  // issues/048
    else if (have->getType() != want) {
      if (have->getType()->isIntegerTy() && want->isIntegerTy()) {
        args[ai] = Builder->CreateSExtOrTrunc(have, want);
      } else if (have->getType()->isPointerTy() && want->isIntegerTy()) {
        args[ai] = Builder->CreatePtrToInt(have, want);
      } else if (have->getType()->isIntegerTy() && want->isPointerTy()) {
        args[ai] = Builder->CreateIntToPtr(have, want);
      }
    }
    ai++;
  }
  // Trim if we somehow produced more args than the target wants.
  if ((int)args.size() > (int)target_fn->arg_size()) {
    args.resize(target_fn->arg_size());
  }

  llvm::Value *res = Builder->CreateCall(target_fn, args);
  if (pn->lvals.n > 0 && pn->lvals.v[0]) {
    Var *dst = pn->lvals.v[0];
    if (!target_fn->getReturnType()->isVoidTy()) {
      put_result(ctx, dst, res);
    }
  }
}

// ifa/200 A3: a constant IF's one successor, and whether an unresolved IF
// traps, are cg_const_if_successor / cg_if_traps_unresolved, shared with
// the C backend. discover_blocks and emit_block_terminator both ask the
// first, so the two cannot disagree on which arm is dead.
static int const_if_successor(EmitCtx &ctx, PNode *n) { return cg_const_if_successor(ctx.fa, n); }

// issues/085: a real, controlled trap (an actual abort() call) for the
// unresolved-condition case -- deliberately not CreateUnreachable(),
// which the rest of this function's Code_IF handling already falls
// back to for other "can't happen" shapes. Unlike those, the
// unresolved-condition case CAN genuinely be reached at runtime (the
// condition was never evaluated, not proven dead), and `unreachable`
// is an optimizer license (UB if actually hit), not a runtime check.
static void emit_abort_trap(EmitCtx &ctx) {
  cg_trap_census("llvm", "unresolved_if_condition", ctx.fn);
  llvm::FunctionType *abort_ty = llvm::FunctionType::get(llvm::Type::getVoidTy(*TheContext), {}, false);
  llvm::FunctionCallee abort_fn = TheModule->getOrInsertFunction("abort", abort_ty);
  Builder->CreateCall(abort_fn);
  Builder->CreateUnreachable();
}

// -------------------------------------------------------------
// Block-terminator emit: given a "closer" PNode (one whose cfg_succ
// exits the current block), emit the LLVM terminator.
//
// For Code_IF with both branches live, critical-edge split blocks
// (t_edge / f_edge) are inserted between the conditional and each
// target.  Without them, phi/phy moves intended for only one branch
// would execute in a block shared by both, corrupting the other branch.
// -------------------------------------------------------------

// ifa/049, as cg.cc's write_c_pnode (dead0/dead1): after a call that can
// only raise, FA keeps only the exception check's pending arm, and the
// other arm's successor is not fa_live. Nothing behind it is emitted; the
// arm itself is a trap (ifa/102: this used to allocate the dead region's
// blocks, emit them empty, and end them in `unreachable`, an optimizer
// licence where C has a trap -- msp_ss's main had 41).
static bool exc_arm_dead(PNode *n, int si) {
  return n && n->code && n->code->kind == Code_IF && n->code->exc_check && n->live && n->fa_live &&
         si < n->cfg_succ.n && n->cfg_succ.v[si] && !n->cfg_succ.v[si]->fa_live;
}

// The same for the code after a send that cannot complete (fa_noreturn):
// emit_pnode traps after the send, and nothing FA did not reach behind it
// is emitted. An fa_live successor (a label other paths reach) still is.
static bool succ_dead(PNode *n, int si) {
  if (exc_arm_dead(n, si)) return true;
  return n && n->code && n->code->kind == Code_SEND && n->fa_live && n->fa_noreturn &&
         si < n->cfg_succ.n && n->cfg_succ.v[si] && !n->cfg_succ.v[si]->fa_live;
}

static llvm::BasicBlock *exc_dead_arm_block(EmitCtx &ctx) {
  llvm::BasicBlock *cur = Builder->GetInsertBlock();
  llvm::BasicBlock *bb = llvm::BasicBlock::Create(*TheContext, "exc.dead", ctx.llvm_fn);
  Builder->SetInsertPoint(bb);
  cg_trap_census("llvm", "jump_to_unreachable_block", ctx.fn);
  Builder->CreateCall(get_intrinsic_decl(llvm::Intrinsic::trap));
  Builder->CreateUnreachable();
  Builder->SetInsertPoint(cur);
  return bb;
}

static void emit_block_terminator_core(EmitCtx &ctx, PNode *closer);
void emit_block_terminator(EmitCtx &ctx, PNode *closer) {
  emit_block_terminator_core(ctx, closer);
  // issues/218: a false edge block a checked subscript branched to, which
  // the IF did not end up using, must still end. cg_raiser_exc_check_if
  // only names an IF emitted with both arms, so this should not happen.
  if (closer && closer->code && closer->code->kind == Code_IF)
    if (llvm::BasicBlock *bb = llvm_direct_exc_edge.get(closer))
      if (!bb->getTerminator()) {
        llvm::IRBuilderBase::InsertPointGuard g(*Builder);
        Builder->SetInsertPoint(bb);
        cg_trap_census("llvm", "jump_to_unreachable_block", ctx.fn);
        Builder->CreateCall(get_intrinsic_decl(llvm::Intrinsic::trap));
        Builder->CreateUnreachable();
      }
}

static void emit_block_terminator_core(EmitCtx &ctx, PNode *closer) {

  if (!closer || !closer->code) {
    { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
    return;
  }
  Code *cd = closer->code;
  switch (cd->kind) {
    case Code_GOTO: {
      llvm::BasicBlock *succ_bb = nullptr;
      if (closer->cfg_succ.n > 0) {
        succ_bb = ctx.label_bb.get(closer->cfg_succ.v[0]);
      }
      if (succ_bb) Builder->CreateBr(succ_bb);
      else { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      break;
    }
    case Code_IF: {
      if (closer->live && closer->fa_live && closer->rvals.n > 0) {
        int only_succ = const_if_successor(ctx, closer);
        if (only_succ >= 0 && closer->cfg_succ.n > only_succ) {
          llvm::BasicBlock *bb = ctx.label_bb.get(closer->cfg_succ.v[only_succ]);
          if (bb) {
            emit_phy_moves(ctx, closer, only_succ);
            emit_phi_moves(ctx, closer, only_succ);
            Builder->CreateBr(bb);
            break;
          }
        }
      }
      llvm::Value *cond = nullptr;
      if (closer->rvals.n > 0)
        cond = value_for_var(ctx, closer->rvals.v[0]);
      // Truncate to i1 if needed.
      if (cond && !cond->getType()->isIntegerTy(1)) {
        cond = Builder->CreateICmpNE(cond,
            llvm::Constant::getNullValue(cond->getType()));
      }
      llvm::BasicBlock *t_bb = nullptr, *f_bb = nullptr;
      if (closer->cfg_succ.n > 0 && closer->cfg_succ.v[0]) {
        t_bb = ctx.label_bb.get(closer->cfg_succ.v[0]);
      }
      if (closer->cfg_succ.n > 1 && closer->cfg_succ.v[1]) {
        f_bb = ctx.label_bb.get(closer->cfg_succ.v[1]);
      }
      bool dead0 = exc_arm_dead(closer, 0), dead1 = exc_arm_dead(closer, 1);
      if (dead0) t_bb = exc_dead_arm_block(ctx);
      if (dead1) f_bb = exc_dead_arm_block(ctx);
      // issues/085: a genuinely unresolved condition (FA gave up,
      // salvaged to NOTYPE/void_type -- not proven dead the way
      // const_if_successor's true_type/false_type check above
      // handles) must not silently branch into, or fall through
      // past, whichever successor happened to have its own basic
      // block -- that would run code that assumed the (never
      // evaluated) condition held. Trapping here is more specific/
      // better-diagnosed than the generic null-cond handling below
      // (cond is nullptr anyway for this case -- an unresolved value
      // can't be materialized).
      //
      //
      // The gate is the C backend's (ifa/200 A3): the IF and some
      // successor are live and fa_live. It used to be (t_bb || f_bb),
      // which also trapped at dead IFs whose successors had blocks: 21
      // suite and 7 corpus sites the C backend never emitted, every one
      // dead (astar's `if False:` body behind `br i1 false`, blocks with
      // no predecessors).
      if (cg_if_traps_unresolved(ctx.fa, closer)) {
        emit_abort_trap(ctx);
        break;
      }
      if (t_bb && f_bb) {
        if (cond) {
          llvm::BasicBlock *t_edge = llvm::BasicBlock::Create(*TheContext, "t_edge", ctx.llvm_fn);
          // issues/218: a checked subscript's out-of-range arm already
          // branches to this IF's false edge block.
          llvm::BasicBlock *f_edge = llvm_direct_exc_edge.get(closer);
          if (!f_edge) f_edge = llvm::BasicBlock::Create(*TheContext, "f_edge", ctx.llvm_fn);
          Builder->CreateCondBr(cond, t_edge, f_edge);
          Builder->SetInsertPoint(t_edge);
          emit_phy_moves(ctx, closer, 0);
          emit_phi_moves(ctx, closer, 0);
          Builder->CreateBr(t_bb);
          Builder->SetInsertPoint(f_edge);
          emit_phy_moves(ctx, closer, 1);
          emit_phi_moves(ctx, closer, 1);
          Builder->CreateBr(f_bb);
        } else if (!closer->live) {
          // issues/279: nothing live depends on which way a dead IF goes
          // (`if isinstance(x.f, C): pass`), so its test was never emitted
          // and either arm is right. Take the first, as cg.cc does. This
          // used to end in `unreachable`, which let LLVM conclude that the
          // code before the IF never ran.
          emit_phy_moves(ctx, closer, 0);
          emit_phi_moves(ctx, closer, 0);
          Builder->CreateBr(t_bb);
        } else {
          { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
        }
      } else if (t_bb && !f_bb) {
        emit_phy_moves(ctx, closer, 0);
        emit_phi_moves(ctx, closer, 0);
        Builder->CreateBr(t_bb);
      } else if (f_bb && !t_bb) {
        emit_phy_moves(ctx, closer, 1);
        emit_phi_moves(ctx, closer, 1);
        Builder->CreateBr(f_bb);
      } else {
        { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      }
      break;
    }
    case Code_SEND: {
      if (closer->prim && closer->prim->index == P_prim_reply) {
        if (ctx.fn->sym && ctx.fn->sym->is_async && ctx.coro_hdl && ctx.coro_id && ctx.async_state) {
          // issues/014: normal-completion exit branches into the
          // same shared cleanup block every suspend/destroy arm
          // uses (ensure_coro_suspend_destroy_bbs) -- see that
          // function's comment for why a separate, duplicated
          // coro.free/coro.end/ret sequence here broke multi-suspend
          // coroutines.
          //
          // issues/022: also store the real return value into
          // async_state (what `await` reads once this coroutine
          // finishes -- rvals[3] is real, the user's actual `return
          // X` expression's value, or the FA-required default for a
          // bare `return`/fall-through), then wake whoever's
          // `await`ing THIS coroutine, if anyone is (async_state.
          // awaiter is null otherwise, e.g. a bare top-level
          // `main()`/`_CG_run_coro(...)` call with nothing awaiting
          // it) -- this is the piece that was missing entirely
          // before: nothing ever re-scheduled an awaiter once the
          // coroutine it was waiting on finished, so any function
          // with 2+ sequential/nested real awaits silently stopped
          // executing after the first suspend.
          llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
          llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
          if (closer->rvals.n >= 4 && closer->rvals.v[3]) {
            llvm::Value *rv = value_for_var(ctx, closer->rvals.v[3]);
            if (rv) {
              llvm::Value *rv64;
              if (rv->getType()->isPointerTy())
                rv64 = Builder->CreatePtrToInt(rv, i64);
              else if (rv->getType()->isIntegerTy())
                rv64 = Builder->CreateZExtOrTrunc(rv, i64);
              else
                rv64 = Builder->getInt64(0);
              Builder->CreateStore(rv64, async_state_field(ctx.async_state, AsyncState_Value));
            }
          }
          Builder->CreateStore(Builder->getInt64(1), async_state_field(ctx.async_state, AsyncState_Done));

          llvm::Value *awaiter = Builder->CreateLoad(ptr_ty, async_state_field(ctx.async_state, AsyncState_Awaiter));
          llvm::Value *has_awaiter = Builder->CreateICmpNE(
              awaiter, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptr_ty)));
          llvm::BasicBlock *wake_bb = llvm::BasicBlock::Create(*TheContext, "wake_awaiter", ctx.llvm_fn);
          llvm::BasicBlock *after_wake_bb = llvm::BasicBlock::Create(*TheContext, "after_wake", ctx.llvm_fn);
          Builder->CreateCondBr(has_awaiter, wake_bb, after_wake_bb);

          Builder->SetInsertPoint(wake_bb);
          llvm::Value *awaiter_hdl = Builder->CreateLoad(ptr_ty, async_state_field(awaiter, AsyncState_CoroHdl));
          llvm::Function *spawn_fn = get_runtime_helper(
              "_CG_event_loop_spawn", llvm::Type::getVoidTy(*TheContext), {ptr_ty});
          Builder->CreateCall(spawn_fn, {awaiter_hdl});
          Builder->CreateBr(after_wake_bb);

          Builder->SetInsertPoint(after_wake_bb);
          ensure_coro_suspend_destroy_bbs(ctx);
          Builder->CreateBr(ctx.coro_suspend_bb);
          break;
        }
        if (ctx.fn->sym && ctx.fn->sym->is_generator && ctx.coro_hdl && ctx.coro_id && ctx.gen_state) {
          // issues/014: normal (fall-through or bare `return`) exit --
          // store the real return value (StopIteration.value) into
          // gen_state before marking done. rvals[3] is real either
          // way: gen_fun_pyda's int64 placeholder for a bare/fall-
          // through exit, or the user's actual `return X` value --
          // both already flow through fn->ret at the IF1 level.
          // Mirrors cg.cc's `co_return %s;` (same value, C backend).
          if (closer->rvals.n >= 4 && closer->rvals.v[3]) {
            llvm::Type *i64 = llvm::Type::getInt64Ty(*TheContext);
            llvm::Value *rv = value_for_var(ctx, closer->rvals.v[3]);
            if (rv) {
              llvm::Value *rv64;
              if (rv->getType()->isPointerTy())
                rv64 = Builder->CreatePtrToInt(rv, i64);
              else if (rv->getType()->isIntegerTy())
                rv64 = Builder->CreateZExtOrTrunc(rv, i64);
              else
                rv64 = Builder->getInt64(0);
              Builder->CreateStore(rv64, gen_state_field(ctx, GenState_RetVal));
            }
          }
          // Mark done BEFORE branching to the shared cleanup block so
          // a subsequent _CG_generator_advance/_send sees it.
          Builder->CreateStore(Builder->getInt64(1), gen_state_field(ctx, GenState_Done));
          ensure_coro_suspend_destroy_bbs(ctx);
          Builder->CreateBr(ctx.coro_suspend_bb);
          break;
        }
        llvm::Type *ret_ty = ctx.llvm_fn->getReturnType();
        if (ret_ty->isVoidTy()) {
          Builder->CreateRetVoid();
        } else {
          // Non-void fn — try to read the return value from
          // rvals[3]; fall back to null if not available so
          // the verifier accepts the function (real semantics
          // can't be honored here, but it's better than
          // shipping a non-terminated BB).
          llvm::Value *rv = nullptr;
          if (closer->rvals.n >= 4) {
            rv = value_for_var(ctx, closer->rvals.v[3]);
          }
          if (rv) {
            if (llvm::Value *a = nil_scalar_adapt(rv, ret_ty)) rv = a;  // issues/048
            if (rv->getType() != ret_ty) {
              if (rv->getType()->isPointerTy() && ret_ty->isPointerTy()) {
                // opaque ptrs.
              } else if (rv->getType()->isIntegerTy() &&
                         ret_ty->isIntegerTy()) {
                rv = Builder->CreateSExtOrTrunc(rv, ret_ty);
              } else if (rv->getType()->isPointerTy() &&
                         ret_ty->isIntegerTy()) {
                rv = Builder->CreatePtrToInt(rv, ret_ty);
              } else if (rv->getType()->isIntegerTy() &&
                         ret_ty->isPointerTy()) {
                rv = Builder->CreateIntToPtr(rv, ret_ty);
              }
            }
            Builder->CreateRet(rv);
          } else {
            Builder->CreateRet(llvm::Constant::getNullValue(ret_ty));
          }
        }
      } else if (closer->cfg_succ.n > 0) {
        // Non-reply SEND that's a block closer — fall
        // through to the next block.
        llvm::BasicBlock *succ_bb =
            ctx.label_bb.get(closer->cfg_succ.v[0]);
        if (succ_bb) Builder->CreateBr(succ_bb);
        else { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      } else {
        { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      }
      break;
    }
    default: {
      if (closer->cfg_succ.n > 0) {
        llvm::BasicBlock *succ_bb =
            ctx.label_bb.get(closer->cfg_succ.v[0]);
        if (succ_bb) Builder->CreateBr(succ_bb);
        else { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      } else if (ctx.llvm_fn->getReturnType()->isVoidTy()) {
        Builder->CreateRetVoid();
      } else {
        { cg_trap_census("llvm", "unreachable_terminator", ctx.fn); Builder->CreateUnreachable(); }
      }
      break;
    }
  }
}

// -------------------------------------------------------------
// Alloca pre-pass: one alloca slot per phi-target Var.
//
// Phi targets are `pn->phi[i]->lvals[0]` and `pn->phy[i]->
// lvals[*]` — Vars whose value flows across cfg edges via
// SSU MOVE PNodes.  Without alloca slots, SSA-bind alone
// can't carry their state across loop back-edges or join
// blocks: each block sees the initial value forever.
// -------------------------------------------------------------

// Union-find for Var equivalence classes.  Two Vars are
// equivalent when linked by a Code_MOVE or by an SSU
// phi/phy pair.  After building the classes we allocate
// one alloca per class containing a phi target.
namespace {
struct VarUF {
  Map<Var *, Var *> parent;
  Var *find(Var *v) {
    Var *p = parent.get(v);
    if (!p || p == v) {
      parent.put(v, v);
      return v;
    }
    Var *root = find(p);
    if (root != p) parent.put(v, root);
    return root;
  }
  void unite(Var *a, Var *b) {
    Var *ra = find(a);
    Var *rb = find(b);
    if (ra != rb) parent.put(ra, rb);
  }
};
}  // anonymous namespace

void discover_phi_targets(EmitCtx &ctx, Fun *f) {
  if (!f || !f->entry || !ctx.llvm_fn) return;
  // Pass A: walk every PNode reachable from f->entry,
  // collect phi/phy targets AND build a Var-equivalence
  // union-find by uniting:
  //   - Code_MOVE: lhs[i] ~ rhs[i]
  //   - phi PNode: lvals[0] ~ each rvals[i]
  //   - phy PNode: each lvals[i] ~ rvals[0]
  // The classes capture chains of SSU Vars representing the
  // same logical variable; allocating one alloca per class
  // makes loop-body reads load from the same slot the
  // back-edge writes to.
  //
  // Known gap (not fixed, ifa/issues/011's dead-code-elimination
  // landing, 2026-07-18): unlike discover_blocks/emit_pnode/
  // emit_block_terminator, this walk has no const_if_successor
  // awareness -- it visits BOTH arms of a constant-condition Code_IF,
  // so a dead arm's phi/phy targets can get an alloca slot allocated
  // for them here even though nothing ever writes/reads it. Harmless
  // (LLVM's own -O2, which llvm_codegen_compile always runs
  // regardless of `-O`, drops unused allocas trivially) and left
  // alone deliberately -- fixing it would mean threading
  // const_if_successor through a FOURTH cfg_succ walk for a purely
  // cosmetic win, unlike the other three fixes which closed actual
  // correctness/dead-code gaps.
  Vec<PNode *> stack;
  Vec<PNode *> seen;
  stack.add(f->entry);
  seen.set_add(f->entry);
  VarUF uf;
  Vec<Var *> phi_targets;
  Vec<Var *> seen_targets;
  while (stack.n) {
    PNode *cur = stack.pop();
    auto allocable = [](Var *v) -> bool {
      if (!v) return false;
      if (v->sym && v->sym->is_constant) return false;
      if (v->sym && v->sym->is_fun) return false;
      if (v->sym && v->sym->is_symbol) return false;
      if (g_var_to_global.get(v)) return false;
      return true;
    };
    // Code_MOVE: do NOT unite lhs~rhs here.  MOVE chains carry
    // values between SSU vars via register bindings (var_map);
    // uniting them through the union-find collapses distinct
    // function args that happen to flow to the same phi target
    // into one alloca slot, clobbering earlier args at entry.
    // phi/phy PNodes below already create all the sharing that
    // loops and joins actually need.
    for (PNode *p : cur->phi) {
      if (!p || p->lvals.n < 1) continue;
      Var *lv = p->lvals.v[0];
      if (lv && lv->live && allocable(lv) && seen_targets.set_add(lv))
        phi_targets.add(lv);
      for (int i = 0; i < p->rvals.n; i++) {
        Var *rv = p->rvals.v[i];
        if (lv && rv && allocable(lv) && allocable(rv)) uf.unite(lv, rv);
      }
    }
    for (PNode *p : cur->phy) {
      if (!p || p->rvals.n < 1) continue;
      Var *rv = p->rvals.v[0];
      for (int i = 0; i < p->lvals.n; i++) {
        Var *lv = p->lvals.v[i];
        if (lv && lv->live && allocable(lv) && seen_targets.set_add(lv))
          phi_targets.add(lv);
        if (lv && rv && allocable(lv) && allocable(rv)) uf.unite(lv, rv);
      }
    }
    for (PNode *s : cur->cfg_succ) {
      if (s && seen.set_add(s)) stack.add(s);
    }
  }
  if (phi_targets.n == 0) return;

  // Pass B: allocate one alloca per phi-target equivalence
  // class (representative = uf.find()).  All Vars in the
  // class share the same slot via ctx.alloca_map.
  llvm::BasicBlock *entry_bb = ctx.label_bb.get(f->entry);
  if (!entry_bb) return;
  llvm::IRBuilder<>::InsertPointGuard guard(*Builder);
  if (entry_bb->empty()) {
    Builder->SetInsertPoint(entry_bb);
  } else {
    Builder->SetInsertPoint(&entry_bb->front());
  }
  Vec<Var *> all_vars;
  uf.parent.get_keys(all_vars);

  auto get_concrete_type = [](Var *u) -> Sym * {
    if (u->type && u->type != sym_void && u->type != sym_void_type)
      return u->type;
    if (u->sym && u->sym->type && u->sym->type != sym_void && u->sym->type != sym_void_type)
      return u->sym->type;
    return nullptr;
  };

  Map<Var *, llvm::AllocaInst *> class_slot;  // root → alloca
  for (Var *v : phi_targets) {
    Var *root = uf.find(v);
    llvm::AllocaInst *slot = class_slot.get(root);
    if (!slot) {
      Sym *ty = get_concrete_type(v);
      // issues/048: a class holding a `{None, S}` member (a formal and its
      // `is None`-narrowed copies) needs the flag in its slot; a member typed
      // S reads the value field (value_for_var).
      for (Var *u : all_vars)
        if (uf.find(u) == root)
          if (Sym *ut = get_concrete_type(u))
            if (cg_nil_scalar(ut)) {
              ty = ut;
              break;
            }
      if (!ty) {
        for (Var *u : phi_targets) {
          if (uf.find(u) == root && (ty = get_concrete_type(u)))
            break;
        }
      }
      if (!ty) {
        for (Var *u : all_vars) {
          if (uf.find(u) == root && (ty = get_concrete_type(u)))
            break;
        }
      }
      llvm::Type *t = sym_to_llvm_type(ty);
      // ifa/218: members of one class can be different numeric scalars. An
      // `and` / `or` value moves its bool left operand and its int right
      // operand into one variable; the permissive coercion types the result
      // int64 and the operand's copy bool. C declares each with its own type
      // and converts on assignment. One slot must hold the widest of them, or
      // `5` stored in an i1 slot reads back as -1.
      auto wider = [](llvm::Type *a, llvm::Type *b) {
        if (!a || !b || a == b) return false;
        if (b->isFloatingPointTy()) return a->isFloatingPointTy() && a->getPrimitiveSizeInBits() > b->getPrimitiveSizeInBits();
        if (b->isIntegerTy())
          return a->isFloatingPointTy() || (a->isIntegerTy() && a->getIntegerBitWidth() > b->getIntegerBitWidth());
        return false;
      };
      // A `{None, S}` class compares by S, and stays `{None, S}`: the flag
      // must have room whichever member is widest.
      auto scalar_of = [](llvm::Type *x) -> llvm::Type * {
        return is_nil_scalar_llvm_type(x) ? llvm::cast<llvm::StructType>(x)->getElementType(0) : x;
      };
      if (t && (t->isIntegerTy() || t->isFloatingPointTy() || is_nil_scalar_llvm_type(t)))
        for (Var *u : all_vars)
          if (uf.find(u) == root)
            if (Sym *ut = get_concrete_type(u))
              if (llvm::Type *lt = sym_to_llvm_type(ut))
                if (is_nil_scalar_llvm_type(lt) == is_nil_scalar_llvm_type(t) && wider(scalar_of(lt), scalar_of(t)))
                  t = lt;
      if (!t || t->isVoidTy()) t = llvm::PointerType::getUnqual(*TheContext);
      cchar *name = cg_get_string(v);
      slot = Builder->CreateAlloca(t, nullptr, name ? name : "");
      // Zero-initialised, as the C backend's `T x = {};` locals are, so a
      // slot read before any store yields zero, never undef. That is what
      // makes the `noundef` on parameters and returns sound; mem2reg drops
      // the store wherever a real one dominates the read.
      Builder->CreateStore(llvm::Constant::getNullValue(t), slot);
      class_slot.put(root, slot);
    }
    ctx.alloca_map.put(v, slot);
  }
  // Pass C: also map every Var in any allocated class to
  // the shared slot.  Walk the union-find's parent map and
  // assign.
  for (Var *v : all_vars) {
    if (ctx.alloca_map.get(v)) continue;
    Var *root = uf.find(v);
    if (llvm::AllocaInst *slot = class_slot.get(root)) {
      ctx.alloca_map.put(v, slot);
    }
  }
}

// -------------------------------------------------------------
// Pre-pass: allocate an llvm::BasicBlock for the Fun's entry
// PNode and for each Code_LABEL PNode reachable via cfg_succ.
// Registers in `ctx.label_bb`.  BFS — mirrors cg.cc's
// label-discovery via write_c_pnode's recursion + done-set.
//
// A Code_IF PNode with a compile-time-constant condition (see
// const_if_successor) only enqueues its live successor -- matching
// emit_block_terminator's selection exactly, so the dead arm is
// never allocated a BasicBlock at all (previously it was: visible in
// a raw .ll dump as an orphaned "; No predecessors!" block, cleaned
// up only by the mandatory downstream `clang++ -O2` in
// llvm_codegen_compile, never by pyc's own emission).
// -------------------------------------------------------------

void discover_blocks(EmitCtx &ctx, Fun *f) {
  if (!f || !f->entry) return;
  llvm::BasicBlock *entry_bb =
      llvm::BasicBlock::Create(*TheContext, "entry", ctx.llvm_fn);
  ctx.label_bb.put(f->entry, entry_bb);

  Vec<PNode *> worklist;
  Vec<PNode *> seen;
  worklist.add(f->entry);
  seen.set_add(f->entry);
  while (worklist.n) {
    PNode *cur = worklist.pop();
    int only_succ = -1;
    if (cur->code && cur->code->kind == Code_IF && cur->live && cur->fa_live)
      only_succ = const_if_successor(ctx, cur);
    for (int si = 0; si < cur->cfg_succ.n; si++) {
      if (only_succ >= 0 && si != only_succ) continue;
      if (succ_dead(cur, si)) continue;
      PNode *s = cur->cfg_succ.v[si];
      if (!s || !seen.set_add(s)) continue;
      if (s->code && s->code->kind == Code_LABEL) {
        char buf[32];
        snprintf(buf, sizeof(buf), "L%d",
                 s->code->label[0] ? s->code->label[0]->id : (int)seen.n);
        llvm::BasicBlock *bb = llvm::BasicBlock::Create(
            *TheContext, buf, ctx.llvm_fn);
        ctx.label_bb.put(s, bb);
      }
      worklist.add(s);
    }
  }
}

// -------------------------------------------------------------
// SSU phi/phy MOVE emission.  Ports cg.cc:do_phy_nodes /
// do_phi_nodes (lines 739-751) to LLVM-SSA.  IF1's phi and
// phy PNodes encode "MOVE on an edge":
//   pn->phy[i]: at this PNode, lvals[isucc] ← rvals[0]
//   succ->phi[i]: on this edge, lvals[0] ← rvals[pred_idx]
// At LLVM-SSA level the MOVE is just a rebind via
// put_result (matches our emit_move treatment).  These get
// called from emit_pnode AFTER each PNode's main emit, on
// the edge that's being taken.  For IF: separately per
// branch; for GOTO/SEND: on isucc=0.
// -------------------------------------------------------------

void emit_phy_moves(EmitCtx &ctx, PNode *pn, int isucc) {
  if (!pn) return;
  for (PNode *p : pn->phy) {
    if (!p || p->lvals.n <= isucc || p->rvals.n < 1) continue;
    Var *lhs = p->lvals.v[isucc];
    Var *rhs = p->rvals.v[0];
    if (!lhs || !rhs || !lhs->live) continue;
    llvm::Value *src = value_for_var(ctx, rhs);
    if (src) put_result(ctx, lhs, src);
  }
}

void emit_phi_moves(EmitCtx &ctx, PNode *pn, int isucc) {
  if (!pn || pn->cfg_succ.n == 0) return;
  if (isucc < 0 || isucc >= pn->cfg_succ.n) return;
  PNode *succ = pn->cfg_succ.v[isucc];
  if (!succ || succ->phi.n == 0) return;
  int i = succ->cfg_pred_index.get(pn);
  for (PNode *p : succ->phi) {
    if (!p || p->lvals.n < 1 || p->rvals.n <= i) continue;
    Var *lhs = p->lvals.v[0];
    Var *rhs = p->rvals.v[i];
    if (!lhs || !rhs || !lhs->live) continue;
    llvm::Value *src = value_for_var(ctx, rhs);
    if (src) put_result(ctx, lhs, src);
  }
}

// Per-PNode DFS emit.  Mirrors cg.cc:write_c_pnode structure.
// LABEL → switch IRBuilder insert point; MOVE/SEND → inline emit;
// IF/GOTO → emit_block_terminator.  A "closer" PNode (cfg_succ
// targets a Code_LABEL) always ends the current block.
// -------------------------------------------------------------

void emit_pnode(EmitCtx &ctx, PNode *pn, Vec<PNode *> &done) {
  if (!pn || !pn->code) return;
  
  // LABEL: switch to the corresponding BB.  Previous block's
  // closer should have already emitted its terminator.
  if (pn->code->kind == Code_LABEL) {
    llvm::BasicBlock *bb = ctx.label_bb.get(pn);
    if (bb) Builder->SetInsertPoint(bb);
  }
  if (pn->live && pn->fa_live) {
    switch (pn->code->kind) {
      case Code_LABEL:
        break;  // boundary only
      case Code_MOVE:
        if (llvm_taken_exc_reloads.set_in(pn)) break;  // issues/218: the checked subscript did it
        emit_move(ctx, pn);
        break;
      case Code_SEND:
        emit_send(ctx, pn);
        // ifa/049: a call that raises, with no exception check after it,
        // returns at once (cg.cc does the same): the caller's own check
        // sees the pending exception. What follows is unreachable.
        if (pn->fa_noreturn && pn->fa_noreturn_raises && !ctx.fn->sym->is_generator && !ctx.fn->sym->is_async &&
            Builder->GetInsertBlock() &&
            !bb_has_terminator(Builder->GetInsertBlock())) {
          llvm::Type *ret_ty = ctx.llvm_fn->getReturnType();
          if (ret_ty->isVoidTy())
            Builder->CreateRetVoid();
          else
            Builder->CreateRet(llvm::Constant::getNullValue(ret_ty));
          Builder->SetInsertPoint(llvm::BasicBlock::Create(*TheContext, "after.raise", ctx.llvm_fn));
        }
        break;
      case Code_IF:
      case Code_GOTO:
        break;  // terminators handled below
      default:
        break;
    }
  }
  if (pn->code->kind == Code_SEND && pn->fa_live && pn->fa_noreturn && !pn->fa_noreturn_raises &&
      Builder->GetInsertBlock() && !bb_has_terminator(Builder->GetInsertBlock())) {
    // ifa/178, as cg.cc: a send that cannot complete in any contour of
    // this clone (a callee that never returns, a read on None), whether
    // or not DCE kept the send itself. Trap rather than run on into the
    // code after it, which FA never reached (ifa/102: that code was
    // emitted with no values and ended in `unreachable`;
    // tests/expr_evaluator's evaluate).
    cg_trap_census("llvm", "send_does_not_complete", ctx.fn);
    Builder->CreateCall(get_intrinsic_decl(llvm::Intrinsic::trap));
    Builder->CreateUnreachable();
    Builder->SetInsertPoint(llvm::BasicBlock::Create(*TheContext, "after.noreturn", ctx.llvm_fn));
  }
  // Phi/phy edge MOVE emission — mirrors cg.cc:do_phy_nodes /
  // do_phi_nodes at the per-PNode tail switch.  Called AFTER
  // the main emit so phi/phy MOVEs see the just-computed
  // PNode result.  isucc selection mirrors cg.cc:
  //   - IF: per-branch (deferred to emit_block_terminator)
  //   - GOTO / SEND / MOVE / default: isucc=0
  if (pn->code->kind != Code_IF) {
    emit_phy_moves(ctx, pn, 0);
    emit_phi_moves(ctx, pn, 0);
  }
  // Determine if `pn` is a block closer — any cfg_succ that
  // leaves the current block, or no successors at all.
  bool is_closer = (pn->cfg_succ.n == 0);
  for (PNode *s : pn->cfg_succ) {
    if (!s) continue;
    if (s->code && s->code->kind == Code_LABEL) {
      is_closer = true;
      break;
    }
  }
  // Special case: IF / GOTO / SEND-reply are always closers.
  if (pn->code->kind == Code_IF || pn->code->kind == Code_GOTO ||
      (pn->code->kind == Code_SEND && pn->prim &&
       pn->prim->index == P_prim_reply)) {
    is_closer = true;
  }


  if (is_closer && Builder->GetInsertBlock() &&
      !bb_has_terminator(Builder->GetInsertBlock())) {
    emit_block_terminator(ctx, pn);
  }
  // Recurse to successors -- must agree with discover_blocks and
  // emit_block_terminator about which arm of a constant-condition
  // Code_IF is live, or this walk emits content for a PNode
  // discover_blocks never allocated a BasicBlock for (Builder stays
  // at the previous, already-terminated block, corrupting it: "LLVM
  // module verification failed: Terminator found in the middle of a
  // basic block").
  int only_succ = -1;
  if (pn->code->kind == Code_IF && pn->live && pn->fa_live) only_succ = const_if_successor(ctx, pn);
  for (int si = 0; si < pn->cfg_succ.n; si++) {
    if (only_succ >= 0 && si != only_succ) continue;
    if (succ_dead(pn, si)) continue;
    PNode *s = pn->cfg_succ.v[si];
    if (s && done.set_add(s)) {
      emit_pnode(ctx, s, done);
    }
  }
}

// -------------------------------------------------------------
// Per-Fun signature build.  Mirrors cg.cc:write_c_fun_proto
// (line 20) at the LLVM level.
//
// Iteration over positional formals follows the materialized
// translator's pattern (walk f->positional_arg_positions
// rather than f->sym->has), matching the MPosition-based
// lookup `f->args.get(p)`.  Skip dead and is_fun formals (the
// is_fun filter at the C level corresponds to v2's
// `formal_arg->type->is_fun` skip in lower_send_call's
// MPosition routing — the closure self formal isn't part of
// the LLVM signature).
//
// Sret-rewrite: when the result is a value-type RECORD
// (Sym::is_value_type), the materialized side passes the
// caller-provided buffer as an implicit first ptr arg.  R.1
// deferral — left as a TODO.  Most code uses heap-aggregate
// records (the pyc default), so this only affects @pyc_struct
// returns.
// -------------------------------------------------------------

llvm::Function *build_fun_signature(EmitCtx &ctx, Fun *f) {
  if (!f || !f->sym) return nullptr;
  cchar *name = cg_get_string(f);
  if (!name) name = "fn";

  // Reuse existing declaration if some earlier emit (or a
  // forward declare) already created the llvm::Function.
  if (llvm::Function *existing = TheModule->getFunction(name)) {
    ctx.llvm_fn = existing;
    return existing;
  }

  // Return type.  Materialized's sret-rewrite for value-type
  // RECORD returns is a future R.1.2.1 item; for now value-
  // type RECORDS get returned by value (let LLVM lower).
  llvm::Type *ret_ty = llvm::Type::getVoidTy(*TheContext);
  if (f->rets.n == 1 && f->rets.v[0] && f->rets.v[0]->type) {
    ret_ty = sym_to_llvm_type(f->rets.v[0]->type);
    if (!ret_ty) ret_ty = llvm::Type::getVoidTy(*TheContext);
  }
  if (f->sym && f->sym->is_async) {
    ret_ty = llvm::PointerType::getUnqual(*TheContext);
  }
  // issues/014: the coroutine body's real return value is a synthetic
  // int64 placeholder (gen_fun_pyda) that only exists so FA infers an
  // int return type -- force it explicitly rather than trusting that
  // inference, exactly like cg.cc's write_c_fun_proto does for the C
  // backend ("regardless of what FA inferred for f->rets[0]"). What
  // actually flows out at this type is a pointer (gen_state) smuggled
  // through int64, via ptrtoint at every return site (emit_fun,
  // ensure_coro_suspend_destroy_bbs).
  if (f->sym && f->sym->is_generator) {
    ret_ty = llvm::Type::getInt64Ty(*TheContext);
  }

  // Collect param types from positional formals, skipping
  // dead and is_fun (closure-self) formals.  Sub-positions
  // (pos.n > 1, i.e. pattern-match field extractions) are
  // excluded from the LLVM signature; they are materialised
  // by GEP + Load at function entry in emit_fun instead.
  // Order matches cg.cc's iteration so the per-position arg
  // routing in emit_send_call lines up.
  std::vector<llvm::Type *> param_tys;
  Vec<Var *> formal_vars;
  for (MPosition *p : f->positional_arg_positions) {
    if (p->pos.n > 1) continue;
    Var *v = f->args.get(p);
    if (!v || !v->live) continue;
    if (v->sym && v->sym->is_fun) continue;
    if (v->type && v->type->is_fun) continue;
    llvm::Type *pt = v->type ? sym_to_llvm_type(v->type)
                              : llvm::PointerType::getUnqual(*TheContext);
    if (!pt) pt = llvm::PointerType::getUnqual(*TheContext);
    param_tys.push_back(pt);
    formal_vars.add(v);
  }

  llvm::FunctionType *ft = llvm::FunctionType::get(
      ret_ty, param_tys, /*isVarArg=*/false);
  llvm::Function *llvm_fn = llvm::Function::Create(
      ft, llvm::Function::ExternalLinkage, name, TheModule.get());
  // FT-38: a language that assumes loops finish (C, C++) lets LLVM assume it
  // too; otherwise LLVM, like IFA, keeps a loop it can't prove finite.
  if (fassume_loops_terminate) llvm_fn->addFnAttr(llvm::Attribute::MustProgress);

  if (f->sym && (f->sym->is_async || f->sym->is_generator)) {
    llvm_fn->addFnAttr(llvm::Attribute::PresplitCoroutine);
  } else {
    // `noundef` on scalar and pointer parameters and returns, as clang puts on
    // the C backend's C++ functions. Sound because no value pyc emits is undef:
    // locals and globals are zero-initialised (above / emit globals). Not on an
    // aggregate (it would also assert defined padding), and not on coroutines,
    // whose ramp and resume functions are rewritten by CoroSplit.
    auto scalar = [](llvm::Type *t) { return t->isIntegerTy() || t->isFloatingPointTy() || t->isPointerTy(); };
    for (unsigned i = 0; i < llvm_fn->arg_size(); i++)
      if (scalar(llvm_fn->getArg(i)->getType())) llvm_fn->addParamAttr(i, llvm::Attribute::NoUndef);
    if (scalar(ret_ty)) llvm_fn->addRetAttr(llvm::Attribute::NoUndef);
  }

  // Bind each llvm::Argument back to its Var via the per-Fun
  // var_map.  Read sites pick up the bound value through
  // ctx.var_map; cg.cc's equivalent is the cg_get_string ↔
  // arg name correspondence.
  int idx = 0;
  for (llvm::Argument &a : llvm_fn->args()) {
    if (idx >= formal_vars.n) break;
    Var *v = formal_vars.v[idx];
    cchar *vname = cg_get_string(v);
    if (vname) a.setName(vname);
    ctx.var_map.put(v, &a);
    idx++;
  }

  ctx.llvm_fn = llvm_fn;
  return llvm_fn;
}

// Per-Fun emit: build signature, then body.
// -------------------------------------------------------------

void emit_fun(EmitCtx &ctx, Fun *f) {
  if (!f) return;
  if (!build_fun_signature(ctx, f)) return;
  if (f->is_external) return;  // body is in a linked library
  if (!ctx.llvm_fn) return;

  // Pre-pass 1: allocate one llvm::BasicBlock per Code_LABEL PNode
  // so emit_pnode can resolve branch targets without a second walk.
  discover_blocks(ctx, f);
  // Pre-pass 2: alloca slots for phi-target Vars (loop back-edges,
  // if/else joins) so cross-edge writes have stable storage.
  discover_phi_targets(ctx, f);
  llvm::BasicBlock *entry_bb = ctx.label_bb.get(f->entry);
  if (!entry_bb) {
    entry_bb =
        llvm::BasicBlock::Create(*TheContext, "entry", ctx.llvm_fn);
    Builder->SetInsertPoint(entry_bb);
    if (ctx.llvm_fn->getReturnType()->isVoidTy())
      Builder->CreateRetVoid();
    else
      Builder->CreateRet(
          llvm::Constant::getNullValue(ctx.llvm_fn->getReturnType()));
    return;
  }
  Builder->SetInsertPoint(entry_bb);
  
  if (f->sym && (f->sym->is_async || f->sym->is_generator)) {
    llvm::Function *coro_id_fn = get_intrinsic_decl(llvm::Intrinsic::coro_id);
    ctx.coro_id = Builder->CreateCall(coro_id_fn, {
        Builder->getInt32(0),
        llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext)),
        llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext)),
        llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(*TheContext))
    });

    llvm::Function *coro_size_fn = get_intrinsic_decl(llvm::Intrinsic::coro_size, {Builder->getInt64Ty()});
    llvm::Value *size = Builder->CreateCall(coro_size_fn, {});

    // Allocate the frame with the program's allocator (GC_malloc by default).
    llvm::Value *alloc = cg_alloc(size, IFA_ALLOC_CORO, "frame");

    llvm::Function *coro_begin_fn = get_intrinsic_decl(llvm::Intrinsic::coro_begin);
    ctx.coro_hdl = Builder->CreateCall(coro_begin_fn, {ctx.coro_id, alloc});

    // issues/014: allocate the side state struct that smuggles the
    // yielded/sent value across suspension (see gen_state_struct_type
    // for why this can't be the coroutine's own C++-style promise).
    // GC_malloc zero-inits, so value/sent/done start correctly at 0;
    // only coro_hdl needs an explicit store. This struct's *address*,
    // not the raw coro.begin handle, is what P_prim_reply/
    // ensure_coro_suspend_destroy_bbs return as this function's int64
    // result -- __pyc_generator__.handle (09_generator.py) holds it.
    if (f->sym->is_generator) {
      llvm::StructType *gs_ty = gen_state_struct_type();
      llvm::Value *gs_size = Builder->getInt64(
          TheModule->getDataLayout().getTypeAllocSize(gs_ty).getFixedValue());
      llvm::Value *gs_mem = cg_alloc(gs_size, IFA_ALLOC_CORO, "gen_state");
      ctx.gen_state = gs_mem;
      Builder->CreateStore(ctx.coro_hdl, gen_state_field(ctx, GenState_CoroHdl));
    }

    // issues/022: same rationale as is_generator's gen_state above --
    // allocate the side struct that carries this async function's
    // return value and its `awaiter` link (who to wake on
    // completion). GC_malloc zero-inits, so value/awaiter/done start
    // correctly at 0/null; only coro_hdl needs an explicit store.
    // This struct's address, not the raw coro.begin handle, is what
    // every return site (coro_return_value) returns, and what
    // P_prim_await/the P_prim_reply epilogue operate on.
    if (f->sym->is_async) {
      llvm::StructType *as_ty = async_state_struct_type();
      llvm::Value *as_size = Builder->getInt64(
          TheModule->getDataLayout().getTypeAllocSize(as_ty).getFixedValue());
      llvm::Value *as_mem = cg_alloc(as_size, IFA_ALLOC_CORO, "async_state");
      ctx.async_state = as_mem;
      Builder->CreateStore(ctx.coro_hdl, async_state_field(ctx.async_state, AsyncState_CoroHdl));
    }

    // Initial suspend: calling an async function must build and
    // suspend its coroutine frame WITHOUT running any of the body --
    // matching Python's "calling an async def returns a suspended
    // coroutine object" semantics (mirrors the C backend's
    // `std::suspend_always initial_suspend()`, pyc_c_runtime.h).
    // Without this, the body below runs eagerly on the very call
    // that's supposed to just construct the coroutine, and only
    // genuinely suspends at its first real (I/O) await -- observed
    // as async functions with no I/O producing output immediately
    // on the initiating call, before anything ever resumes them.
    llvm::Function *save_fn = get_intrinsic_decl(llvm::Intrinsic::coro_save);
    llvm::Value *save_res = Builder->CreateCall(save_fn, {ctx.coro_hdl});
    llvm::Function *suspend_fn = get_intrinsic_decl(llvm::Intrinsic::coro_suspend);
    llvm::Value *suspend_res = Builder->CreateCall(suspend_fn, {save_res, Builder->getFalse()});

    ensure_coro_suspend_destroy_bbs(ctx);

    llvm::BasicBlock *coro_start_bb =
        llvm::BasicBlock::Create(*TheContext, "coro_start", ctx.llvm_fn);
    llvm::SwitchInst *sw = Builder->CreateSwitch(suspend_res, ctx.coro_suspend_bb, 2);
    sw->addCase(Builder->getInt8(0), coro_start_bb);
    sw->addCase(Builder->getInt8(1), ctx.coro_destroy_bb);

    // Everything from here on (arg storage, the body walk below) must
    // land in coro_start_bb, not entry_bb -- entry_bb now ends at the
    // switch above. f->entry's cfg_succ traversal reaches this same
    // code via ctx.label_bb, so redirect that mapping too: emit_pnode
    // only re-targets the builder for Code_LABEL kinds, but f->entry
    // may or may not be one, and nothing else should ever branch to
    // a function's own entry from inside the function, so remapping
    // it here is safe.
    Builder->SetInsertPoint(coro_start_bb);
    ctx.label_bb.put(f->entry, coro_start_bb);
  }

  // Store each argument into its alloca slot at function entry.
  // discover_phi_targets may assign an alloca to a Var that's also
  // a formal (e.g., a loop that modifies a parameter); without this
  // prestore the first loop iteration reads an uninitialized slot.
  Vec<Var *> bound_vars;
  ctx.var_map.get_keys(bound_vars);
  for (Var *v : bound_vars) {
    llvm::Value *arg_val = ctx.var_map.get(v);
    if (!arg_val || !llvm::isa<llvm::Argument>(arg_val)) continue;
    if (llvm::AllocaInst *slot = ctx.alloca_map.get(v)) {
      Builder->CreateStore(arg_val, slot);
    } else if (llvm::GlobalVariable *gv = g_var_to_global.get(v)) {
      Builder->CreateStore(arg_val, gv);
    }
  }

  // Pattern-arg extraction: for each sub-position formal (pos.n == 2),
  // GEP + Load the field from the parent struct pointer.  These vars
  // were excluded from the LLVM signature by build_fun_signature; they
  // must be materialised here so the function body can use them.
  for (MPosition *p : f->positional_arg_positions) {
    if (p->pos.n != 2) continue;
    Var *sub_var = f->args.get(p);
    if (!sub_var || !sub_var->live) continue;
    if (sub_var->type && sub_var->type->is_fun) continue;
    // Build the parent position (drop the last component).
    MPosition pp;
    pp.push((int)Position2int(p->pos.v[0]));
    MPosition *parent_pos = cannonicalize_mposition(pp);
    Var *parent_var = f->args.get(parent_pos);
    if (!parent_var || !parent_var->type) continue;
    llvm::Value *parent_val = ctx.var_map.get(parent_var);
    if (!parent_val) continue;
    llvm::StructType *struct_ty = sym_to_llvm_struct(parent_var->type);
    if (!struct_ty) continue;
    int field_idx = (int)Position2int(p->pos.v[1]) - 1;
    if (field_idx < 0 || field_idx >= (int)struct_ty->getNumElements()) continue;
    if (struct_ty->getElementType(field_idx)->isArrayTy()) continue;  // ifa/201: no such member
    llvm::Value *gep =
        Builder->CreateStructGEP(struct_ty, parent_val, field_idx, "pat_gep");
    llvm::Type *field_ty = struct_ty->getElementType(field_idx);
    llvm::Value *loaded = Builder->CreateLoad(field_ty, gep, "pat");
    if (llvm::AllocaInst *slot = ctx.alloca_map.get(sub_var))
      Builder->CreateStore(loaded, slot);
    else
      ctx.var_map.put(sub_var, loaded);
  }

  // Rebuild cfg_pred_index so emit_phi_moves selects the correct
  // predecessor's rval (mirrors write_c_fun's call in cg.cc:909).
  rebuild_cfg_pred_index(f);

  // DFS emit from entry.  emit_pnode handles MOVE / SEND /
  // LABEL switching / terminator emission.
  Vec<PNode *> done;
  done.set_add(f->entry);
  emit_pnode(ctx, f->entry, done);

  // Any BB without a terminator (rare — should only happen
  // when the closer-detection missed a case) gets an
  // unreachable so verifyModule doesn't reject the function.
  for (llvm::BasicBlock &bb : *ctx.llvm_fn) {
    if (!bb_has_terminator(bb)) {
      Builder->SetInsertPoint(&bb);
      if (!llvm::pred_empty(&bb)) cg_trap_census("llvm", "unterminated_block", ctx.fn);
      Builder->CreateUnreachable();
    }
  }
}

}  // namespace

void ifa_cg_set_allocator(cchar *name, bool tagged) {
  cg_alloc_name = name && *name ? name : "GC_malloc";
  cg_alloc_tagged = tagged;
}

// -------------------------------------------------------------
// Public entry.
// -------------------------------------------------------------

bool cg_emit_llvm(FA *fa, Fun *main_fun) {
  if (!fa || !TheModule) return false;
  reset_state();
  cg_plan_unset_fields(fa);  // issues/219: before any record is laid out
  cg_plan_shared_layout(fa);  // pyc issues/225: likewise

  // ifa/issues/029/030: creator-Fun -> method-slot registrations,
  // consumed by emit_send_clone (slot stores) and emit_send_call
  // (classtag dispatch). Shared with the C backend.
  cg_plan_concrete_tags(fa);  // ifa/206 step 2: before any tag is named

  // Pass 0: declare module-level globals so per-Fun emit can
  // resolve global Var operands.  Without this, loads/stores
  // to class-prototype globals (`@A`, `@y` etc.) silently
  // resolve to null and pyc-generated class-attribute stores
  // segfault at runtime.
  declare_globals(fa);

  // Pass 1: declare all functions (signature only).  Without
  // this pre-pass, emit_send_call's `TheModule->getFunction`
  // lookup misses for any callee declared later in fa->funs
  // order, silently dropping the call.  This is the standard
  // LLVM forward-declare pattern.
  std::vector<EmitCtx *> ctxs;
  for (Fun *f : fa->funs) {
    if (!f || !f->live) continue;
    EmitCtx *ctx = new EmitCtx();
    ctx->fa = fa;
    ctx->fn = f;
    ctx->llvm_fn = nullptr;
    build_fun_signature(*ctx, f);
    ctxs.push_back(ctx);
  }

  // Pass 2: emit bodies.  Each ctx already has its
  // llvm_fn and per-formal var_map bindings from Pass 1.
  // For the main_fun, prepend a GC_malloc-and-store prelude
  // for every ptr-to-struct global — mirrors the
  // materialized emit's class-prototype init pass.
  for (EmitCtx *ctx : ctxs) {
    emit_fun(*ctx, ctx->fn);
  }

  // Now do a separate pass: for main_fun specifically, emit
  // the class-prototype init prelude at the start of its
  // entry block.  Done after Pass 2 so the LLVM Module has
  // all functions declared (`cg_alloc` and friends).
  // Splice via SetInsertPoint to entry's first non-PHI inst
  // — since LLVM doesn't have a "prepend" API, we use a
  // helper BB approach: create a new BB, set as entry, emit
  // prelude there, then Br to the old entry.
  if (main_fun) {
    for (EmitCtx *ctx : ctxs) {
      if (ctx->fn != main_fun) continue;
      if (!ctx->llvm_fn) break;
      llvm::BasicBlock *old_entry =
          &ctx->llvm_fn->getEntryBlock();
      llvm::BasicBlock *new_entry = llvm::BasicBlock::Create(
          *TheContext, "main_prelude", ctx->llvm_fn, old_entry);
      Builder->SetInsertPoint(new_entry);
      // Emit GC_malloc + store for every ptr-to-struct global.
      // Dedupe by GlobalVariable — multiple Vars can map to
      // the same GV (e.g. aliased class refs), and emitting
      // a fresh malloc per alias would clobber the slot.
      Vec<Var *> keys;
      g_var_to_global.get_keys(keys);
      Vec<llvm::GlobalVariable *> seen_gvs;
      for (Var *v : keys) {
        llvm::GlobalVariable *gv = g_var_to_global.get(v);
        if (!gv || !v || !v->type) continue;
        if (v->type->type_kind != Type_RECORD) continue;
        if (!seen_gvs.set_add(gv)) continue;
        llvm::StructType *struct_ty = sym_to_llvm_struct(v->type);
        if (!struct_ty || !struct_ty->isSized()) continue;
        uint64_t sz =
            TheModule->getDataLayout().getTypeAllocSize(struct_ty);
        llvm::Value *sz_v = llvm::ConstantInt::get(
            llvm::Type::getInt64Ty(*TheContext), sz);
        cchar *nm = cg_get_string(v);
        llvm::Value *p = cg_alloc(sz_v, IFA_ALLOC_GLOBAL, nm ? nm : "proto");
        Builder->CreateStore(p, gv);
      }
      Builder->CreateBr(old_entry);
      break;
    }
  }
  // ifa/200 A1: every blind cast the field and dispatch arms recorded is
  // checked once, fatally, as c_codegen_print_c does for C (ifa/122).
  cg_check_layout_contract();
  return true;
}

// ifa/issues/212: the type mapper, for llvm.cc's exported entry points.
llvm::Type *cg_llvm_type_of(Sym *s) { return sym_to_llvm_type(s); }

llvm::Value *llvm_emit_get_var(Var *v) {
  return g_active_emit_ctx ? value_for_var(*g_active_emit_ctx, v) : nullptr;
}

void llvm_emit_put_result(Var *dst, llvm::Value *val) {
  if (g_active_emit_ctx && dst && val) {
    put_result(*g_active_emit_ctx, dst, val);
  }
}

llvm::Type *llvm_emit_type(Sym *s) { return sym_to_llvm_type(s); }

llvm::Value *llvm_emit_record_field(Sym *rec_ty, llvm::Value *obj, int idx, Sym **out_field_ty) {
  if (!rec_ty || !obj || rec_ty->type_kind != Type_RECORD) return nullptr;
  if (idx < 0 || idx >= rec_ty->has.n) return nullptr;
  if (!llvm_member_exists(rec_ty, idx)) return nullptr;
  llvm::StructType *st = sym_to_llvm_struct(rec_ty);
  if (!st || st->isOpaque()) return nullptr;
  unsigned slot = (unsigned)llvm_fld(rec_ty, idx);
  if (slot >= st->getNumElements()) return nullptr;
  llvm::Type *fty = st->getElementType(slot);
  if (out_field_ty) *out_field_ty = rec_ty->has[idx] ? rec_ty->has[idx]->type : nullptr;
  llvm::Value *gep = Builder->CreateStructGEP(st, obj, slot);
  return Builder->CreateLoad(fty, gep);
}

llvm::Value *llvm_emit_classtag_eq(Sym *rec_ty, llvm::Value *obj) {
  if (!rec_ty || !obj || !obj->getType()->isPointerTy() || !cg_has_classtag(rec_ty)) return nullptr;
  llvm::Type *ptr_ty = llvm::PointerType::getUnqual(*TheContext);
  llvm::Value *tag = Builder->CreateLoad(ptr_ty, obj, "wb_tag");
  llvm::GlobalVariable *g = get_classtag_global(rec_ty);
  return Builder->CreateICmpEQ(tag, g, "wb_tageq");
}
