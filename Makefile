# Makefile for IFA

all: defaulttarget

MODULE=ifa
DEBUG=1
# On by default; see the top-level Makefile. `make OPTIMIZE=` turns it off.
OPTIMIZE=1
#PROFILE=1
# Boehm GC is a hard dependency — no non-GC build path.
#LEAK_DETECT=1
#VALGRIND=1
TEST_EXEC=ifa_tests

CXX ?= clang++
AR ?= llvm-ar
PREFIX ?= /usr/local

OS_TYPE = $(shell uname -s | \
  awk '{ split($$1,a,"_"); printf("%s", a[1]);  }')
OS_VERSION = $(shell uname -r | \
  awk '{ split($$1,a,"."); sub("V","",a[1]); \
  printf("%d%d%d",a[1],a[2],a[3]); }')
ARCH = $(shell uname -m)
ifeq ($(ARCH),i386)
  ARCH = x86
endif
ifeq ($(ARCH),i486)
  ARCH = x86
endif
ifeq ($(ARCH),i586)
  ARCH = x86
endif
ifeq ($(ARCH),i686)
  ARCH = x86
endif

ifeq ($(OS_TYPE),Darwin)
  AR_FLAGS = crvs
else
  AR_FLAGS = crv
endif

MAJOR=0
MINOR=5

BUILD_VERSION = $(shell git show-ref 2> /dev/null | head -1 | cut -d ' ' -f 1)
ifeq ($(BUILD_VERSION),)
  BUILD_VERSION = $(shell cat BUILD_VERSION 2>/dev/null)
endif
VERSIONCFLAGS += -DMAJOR_VERSION=$(MAJOR) -DMINOR_VERSION=$(MINOR) -DBUILD_VERSION=\"$(BUILD_VERSION)\"

CFLAGS += -MMD -MP -Wall
ifdef DEBUG
CFLAGS += -g -DDEBUG=1
endif
# PORTABLE=1 (a release build, `make dist`): no -march=native, so the
# binary runs on any CPU of its architecture, not only the build host's.
ifdef PORTABLE
MARCH =
else
MARCH = -march=native
endif
ifdef OPTIMIZE
CFLAGS += -O3 $(MARCH)
endif
ifdef PROFILE
CFLAGS += -pg
endif
ifdef VALGRIND
CFLAGS += -DVALGRIND_TEST
endif

# DParser. When a dparser checkout sits beside ifa (../dparser: the layout of
# every project that vendors both as subtrees, e.g. pyc and langwb), use its
# headers, archive and make_dparser, never a system install: a header from
# one dparser and an archive from another disagree on D_Parser's layout.
# The parent project builds it first; the rule below only covers `make -C ifa`
# on a fresh tree. Otherwise (a standalone ifa), the installed dparser.
DPARSER_DIR ?= $(if $(wildcard ../dparser/dparse.h),$(abspath ../dparser))
ifneq ($(DPARSER_DIR),)
  DPARSER_LIB  = $(DPARSER_DIR)/libdparse_gc.a
  MAKE_DPARSER = $(DPARSER_DIR)/make_dparser
  DPARSER_DEPS = $(DPARSER_LIB) $(MAKE_DPARSER)
  DPARSER_INC  = -I$(DPARSER_DIR)
else
  DPARSER_LIB  = -ldparse_gc
  MAKE_DPARSER = make_dparser
  DPARSER_DEPS =
  DPARSER_INC  =
endif

# $(DPARSER_INC) after ifa's own directories (dparser's also holds a parse.h
# and an arg.h, which would shadow frontend/parse.h and common/arg.h) and
# before every system include directory (an installed dparse.h).
CFLAGS += -I. -Icommon -Iif1 -Ifrontend -Ioptimize -Icodegen -Ianalysis $(DPARSER_INC) -I/opt/homebrew/include
LDFLAGS += -L/usr/local/lib -L/opt/homebrew/lib

# GC configuration
ifeq ($(OS_TYPE),Darwin)
GC_CFLAGS += -I/usr/local/include
ifneq ($(wildcard /opt/homebrew/include),)
  GC_CFLAGS += -I/opt/homebrew/include
endif
ifneq ($(wildcard /opt/homebrew/lib),)
  LDFLAGS += -L/opt/homebrew/lib
endif
else
GC_CFLAGS += -I/usr/local/include
LIBS += -lrt -lpthread
endif

CFLAGS += -DUSE_GC $(GC_CFLAGS)
LIBS += -lgc -lgccpp
ifdef LEAK_DETECT
CFLAGS += -DLEAK_DETECT $(GC_CFLAGS)
LIBS += -lleak
endif

# LLVM Configuration
LLVM_CONFIG ?= $(shell command -v llvm-config 2>/dev/null || echo /opt/homebrew/opt/llvm/bin/llvm-config)
LLVM_CXXFLAGS = $(shell $(LLVM_CONFIG) --cxxflags)
LLVM_LDFLAGS = $(shell $(LLVM_CONFIG) --ldflags --libs core irreader executionengine mcjit native target CodeGen AsmPrinter AsmParser passes linker ipo | sed 's/-NDEBUG //')
# Removed -NDEBUG as DEBUG=1 is often set. LLVM_CXXFLAGS usually includes appropriate -DNDEBUG or not.

CFLAGS += $(LLVM_CXXFLAGS)
LDFLAGS_EXEC = $(LDFLAGS) # path/rpath flags for executables; LLVM_LDFLAGS added after objects

CFLAGS += -std=c++23
CPPFLAGS += $(CFLAGS)

LIBS += $(DPARSER_LIB) -lm
ifneq ($(OS_TYPE),CYGWIN)
ifneq ($(OS_TYPE),Darwin)
  LIBS += -lrt
endif
endif

PLIB_SRCS = common/arg.cc common/config.cc common/misc.cc common/service.cc \
            common/vec.cc common/vec_test.cc common/unit.cc common/log.cc \
            common/fail.cc common/html.cc common/ifa_version.cc
PLIB_OBJS = $(PLIB_SRCS:%.cc=%.o)

LIB_SRCS = ifa.cc main.cc \
	if1/ast.cc if1/builtin.cc if1/fun.cc if1/if1.cc if1/num.cc if1/pattern.cc \
	if1/pnode.cc if1/prim.cc if1/prim_data.cc if1/sym.cc if1/var.cc \
	analysis/fa.cc analysis/pdb.cc analysis/graph.cc analysis/clone.cc analysis/ifalog.cc \
	analysis/escape.cc analysis/fa_census.cc analysis/fa_debug.cc analysis/fa_flags.cc analysis/fa_lattice.cc analysis/fa_prims.cc analysis/overwrite.cc \
	codegen/codegen_common.cc codegen/cg.cc codegen/llvm.cc \
	codegen/cg_emit_llvm.cc codegen/jit.cc \
	optimize/cfg.cc optimize/dead.cc optimize/dom.cc optimize/inline.cc optimize/loop.cc optimize/ssu.cc \
	optimize/exc_check_fold.cc \
	testing/parse_ir.cc testing/write_ir.cc testing/test_callbacks.cc \
	testing/printer_util.cc testing/ir_builder.cc testing/ir_builder_test.cc \
	testing/ir_shapes.cc \
	testing/print_finalize.cc testing/print_cfg.cc testing/print_ssu.cc \
	testing/print_dom.cc testing/print_loops.cc testing/print_argpos.cc \
	testing/print_patterns.cc testing/print_fa.cc testing/print_fa_converge.cc \
	testing/print_explorer.cc \
	testing/print_dispatch.cc testing/print_clone.cc testing/print_dce.cc \
	testing/print_codegen.cc testing/print_inline.cc \
	testing/print_escape.cc \
	testing/fa_setup.cc testing/roundtrip_test.cc testing/lattice_test.cc \
	testing/escape_test.cc
LIB_OBJS = $(LIB_SRCS:%.cc=%.o)

IFA_DEPEND_SRCS = main.cc frontend/parse.cc frontend/scope.cc frontend/make_ast.cc frontend/ast_to_if1.cc \
	codegen/codegen_common.cc codegen/cg.cc codegen/llvm.cc
IFA_SRCS = $(IFA_DEPEND_SRCS) frontend/v.g.d_parser.cc frontend/python.g.d_parser.cc
IFA_OBJS = $(IFA_SRCS:%.cc=%.o)

EXECUTABLE_FILES = ifa ifa-test
LIBRARY = libifa_gc.a
INSTALL_LIBRARIES = $(LIBRARY)
MANPAGES = ifa.1

AUX_FILES = $(MODULE)/index.html $(MODULE)/manual.html $(MODULE)/faq.html $(MODULE)/ifa.1 $(MODULE)/ifa.cat
TAR_FILES = $(AUX_FILES)

ifeq ($(OS_TYPE),CYGWIN)
EXECUTABLES = $(EXECUTABLE_FILES:%=%.exe)
IFA = ifa.exe
MAKE_PRIMS = make_prims.exe
MAKE_CAST_CODE = make_cast_code.exe
else
EXECUTABLES = $(EXECUTABLE_FILES)
IFA = ifa
MAKE_PRIMS = make_prims
MAKE_CAST_CODE = make_cast_code
endif

CLEAN_FILES += *.cat tests/*.out tests/*.c frontend/*.d_parser.cc frontend/*.d_parser.h \
	$(MAKE_CAST_CODE) \
	$(PLIB_OBJS:.o=.d) $(LIB_OBJS:.o=.d) $(IFA_OBJS:.o=.d) $(IFA_TEST_OBJS:.o=.d)

DEPEND_SRCS = $(IFA_DEPEND_SRCS) $(LIB_SRCS)

defaulttarget: $(EXECUTABLES) $(LIBRARY) ifa.cat

install:
	cp $(EXECUTABLES) $(PREFIX)/bin
	cp $(MANPAGES) $(PREFIX)/man/man1
	cp $(INSTALL_LIBRARIES) $(PREFIX)/lib

deinstall:
	rm $(EXECUTABLES:%=$(PREFIX)/bin/%)
	rm $(MANPAGES:%=$(PREFIX)/man/man1/%)
	rm $(INSTALL_LIBRARIES:%=$(PREFIX)/lib/%)

$(IFA): $(IFA_OBJS) $(LIB_OBJS) $(PLIB_OBJS)
	$(CXX) $(CFLAGS) $(LDFLAGS_EXEC) -o $@ $^ $(LIBS) $(LLVM_LDFLAGS)

# IF1-level test harness. Links against the static library so the
# archive can skip main.o (ifa_test_main.o provides its own main) and
# also skip frontend objects pulled in by ifa.cc that we don't need.
IFA_TEST_OBJS = testing/ifa_test_main.o
ifa-test: $(IFA_TEST_OBJS) $(LIBRARY)
	$(CXX) $(CFLAGS) $(LDFLAGS_EXEC) -o $@ $(IFA_TEST_OBJS) $(LIBRARY) $(LIBS) $(LLVM_LDFLAGS)

# `ar` is additive — `crv` inserts/replaces but never removes
# members.  When a source file is dropped from LIB_SRCS, its
# .o would otherwise linger in the archive across rebuilds,
# leaking obsolete symbols into the link line.  Two guards:
#   1. Delete the archive first so each rebuild starts clean.
#   2. Depend on Makefile so editing LIB_SRCS triggers re-archive
#      even when no individual .o needs rebuilding.
$(LIBRARY): $(LIB_OBJS) $(PLIB_OBJS) Makefile
	$(RM) $@
	$(AR) $(AR_FLAGS) $@ $(LIB_OBJS) $(PLIB_OBJS)

$(MAKE_PRIMS): tools/make_prims.cc
	$(CXX) $(CFLAGS) $(LDFLAGS) -o $@ $^ $(LIBS)

$(MAKE_CAST_CODE): if1/make_cast_code.cc
	$(CXX) -std=c++23 -o $@ $^

if1/cast_code.cc if1/check_cast.cc: $(MAKE_CAST_CODE)
	(cd if1 && ../$(MAKE_CAST_CODE))

if1/num.o if1/if1.o if1/builtin.o: if1/check_cast.cc if1/cast_code.cc

ifa.cat: ifa.1
	rm -f ifa.cat
	nroff -man ifa.1 | sed -e 's/.//g' > ifa.cat

frontend/v.g.d_parser.cc: frontend/v.g frontend/c.g $(DPARSER_DEPS)
	(cd frontend && $(MAKE_DPARSER) -v -Xcc -I v.g)

frontend/python.g.d_parser.cc: frontend/python.g $(DPARSER_DEPS)
	(cd frontend && $(MAKE_DPARSER) -v -Xcc -I python.g)

%.g.d_parser.cc: %.g $(DPARSER_DEPS)
	$(MAKE_DPARSER) -v -Xcc -I $<

# Only when missing (no FORCE): a parent project that vendors dparser
# rebuilds it before recursing here, and two makes in one dparser race.
ifneq ($(DPARSER_DIR),)
$(DPARSER_LIB):
	$(MAKE) -C $(DPARSER_DIR) D_USE_GC=1 libdparse_gc.a make_dparser
# Its own recipe: a parent project may build only the archive, and with no
# recipe make's built-in `%: %.c` compiled make_dparser.c with ifa's C++
# flags (`-std=c++23` on a C file).
$(MAKE_DPARSER): | $(DPARSER_LIB)
	$(MAKE) -C $(DPARSER_DIR) D_USE_GC=1 make_dparser
# Relink the executables when the archive changes.
$(IFA) ifa-test: $(DPARSER_LIB)
endif

LICENSE.i: LICENSE
	rm -f LICENSE.i
	cat $< | sed s/\"/\\\\\"/g | sed s/\^/\"/g | sed s/$$/\\\\n\"/g | sed 's/%/%%/g' > $@

COPYRIGHT.i: LICENSE
	rm -f COPYRIGHT.i
	head -1 LICENSE | sed s/\"/\\\\\"/g | sed s/\^/\"/g | sed s/$$/\\\\n\"/g > $@

main.o: LICENSE.i COPYRIGHT.i

# The compilation explorer's page assets (common/explorer/), each wrapped in
# a C++ raw string literal that common/html.cc #includes.
EXPLORER_INC = common/explorer/explorer.css.inc common/explorer/explorer.html.inc common/explorer/explorer.js.inc

common/explorer/%.inc: common/explorer/%
	{ printf 'R"PYCEXPLORER('; cat $<; printf ')PYCEXPLORER"\n'; } > $@

common/html.o: $(EXPLORER_INC)

common/ifa_version.o: Makefile common/ifa_version.cc
	$(CXX) $(CFLAGS) $(VERSIONCFLAGS) -c common/ifa_version.cc -o common/ifa_version.o

clean:
	\rm -f *.o common/*.o if1/*.o frontend/*.o optimize/*.o codegen/*.o analysis/*.o testing/*.o core *.core *.gmon $(EXECUTABLES) $(CLEAN_FILES) LICENSE.i COPYRIGHT.i $(EXPLORER_INC)
	\rm -f *.d common/*.d if1/*.d frontend/*.d optimize/*.d codegen/*.d analysis/*.d testing/*.d

realclean: clean
	\rm -f *.a *.orig *.rej

-include $(PLIB_OBJS:.o=.d) $(LIB_OBJS:.o=.d) $(IFA_OBJS:.o=.d) $(IFA_TEST_OBJS:.o=.d)

# Test target for LLVM backend.
#
# `IFA_LLVM=1 ./ifa test_llvm.v` runs the LLVM codegen and then
# `llvm_codegen_compile` (codegen/llvm.cc) spawns clang itself to
# produce the final `test_llvm` binary — including the
# -lm -lgc -lgccpp link flags needed for GC_malloc references in
# the emitted IR. No separate clang invocation needed here. See
# issue 012 for the history.
#
# Both backends run it, and each must print test_llvm.v.expected exactly:
# the exit status alone let LLVM print every string as "(null)" unnoticed.
test_llvm: ifa
	@echo "Testing LLVM backend..."
	rm -f test_llvm
	IFA_LLVM=1 ./ifa test_llvm.v
	@echo "Running test_llvm..."
	./test_llvm > test_llvm.out
	diff -u test_llvm.v.expected test_llvm.out
	@echo "Testing C backend..."
	rm -f test_llvm
	./ifa test_llvm.v
	./test_llvm > test_llvm.out
	diff -u test_llvm.v.expected test_llvm.out
	rm -f test_llvm.out
	@echo "Test passed!"

# ifa-test runs one --phase at a time. The driver loop here iterates
# every registered phase so a single `make test-ir` covers them all.
test: ifa ifa-test
	./ifa --test
	$(MAKE) test-ir

test-ir: ifa-test
	@set -e; for phase in `./ifa-test --list-phases`; do \
	  echo "=== ifa-test --phase $$phase ==="; \
	  ./ifa-test --phase $$phase; \
	done

test-ir-rebless: ifa-test
	@set -e; for phase in `./ifa-test --list-phases`; do \
	  echo "=== ifa-test --phase $$phase --rebless ==="; \
	  ./ifa-test --phase $$phase --rebless; \
	done

.PHONY: test test-ir test-ir-rebless test_llvm clean realclean install deinstall
