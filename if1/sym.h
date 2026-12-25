#ifndef _sym_h_
#define _sym_h_

#include <stdio.h>
#include "ifa.h"
#include "ifadefs.h"
#include "num.h"

class Var;
class Fun;
class AType;
class CreationSet;
class MType;
class Scope;
class AST;
class Code;
class LabelMap;
class Sym;
class IFAAST;
class IFASymbol;
namespace llvm {
class Value;
class Type;
class DIType;
}  // namespace llvm

enum Type_kind {
  Type_NONE,         // Sym is not a type
  Type_UNKNOWN,      // type is not given (e.g. type parameter, forward decl)
  Type_SUM,          // one thing or another (e.g. int | float)
  Type_RECORD,       // things with names (nominally unordered)
  Type_FUN,          // takes a set of types to a return type
  Type_REF,          // pointer (not currently handled)
  Type_TAGGED,       // tag + type (used for variant types)
  Type_PRIMITIVE,    // builtin things (e.g. int and float)
  Type_APPLICATION,  // application of a Type_ALIAS with args
  Type_VARIABLE,     // type variable
  Type_ALIAS         // a type by another name, possible with constraints
};

enum Sym_Intent { Sym_IN, Sym_INOUT, Sym_OUT };
#define is_Sym_OUT(_x) ((_x)->intent == Sym_OUT)

extern cchar *type_kind_string[];

#define CLEAR_VARIABLE(_m) memset(&(_m), 0, sizeof(_m))

#define LOCALLY_NESTED -1
#define DISPATCH_ARITY_DYNAMIC -2  // Sym::dispatch_arity: only a CS with no static arity

class BasicSym : public gc {
 public:
  int id;                // unique number
  cchar *name;           // user level name
  Sym *in;               // containing module, class, function
  Sym *type;             // type of the symbol
  Sym *aspect;           // masquarade as type (e.g. superclass)
  Sym *must_specialize;  // dispatch constraints
  Sym *must_implement;   // type checking constraints
  // ifa/185: a dispatch constraint on a formal's ARITY, -1 for none. A
  // CreationSet matches only if it has a static arity equal to this one.
  // Arity is part of a fixed-arity container's type (ifa/132), so this
  // refines must_specialize the way a subclass does: a call whose
  // receiver holds tuples of several arities reaches one target per
  // arity, each seeing only its own, with no contour split.
  // DISPATCH_ARITY_DYNAMIC instead admits only a CS with NO static arity
  // (a runtime-length tuple, on list layout).
  int dispatch_arity;
  IFAAST *ast;           // AST node which defined this symbol
  Var *var;              // used by fa.cpp
  IFASymbol *asymbol;    // front end interface object
  int nesting_depth;     // nested function depth (or LOCALLY_NESTED)
  cchar *cg_string;      // used by cg.cpp
  llvm::Value *llvm_value;

  unsigned int is_builtin : 1;      // Sym is builtin to the compiler
  unsigned int is_read_only : 1;    // Sym is read only
  unsigned int is_constant : 1;     // Sym is a constant
  unsigned int is_lvalue : 1;       // Sym is an lvalue
  unsigned int is_local : 1;        // Sym is local (can be converted into SSU)
  // ifa/issues/039: some USE of this local is reachable by a path that
  // does not assign it. Lives on the Sym, not the Var, because SSU
  // RENAMES Vars (`new Var(v->sym)`) after find_maybe_unbound runs, so
  // a flag on the pre-rename Var never reaches FA. The sym is shared
  // across every renamed copy and is per-function for a local, which is
  // exactly the granularity this fact has.
  unsigned int maybe_unbound : 1;
  // ifa/issues/039: NO path reaching some use assigns this local
  // (`def f(): print(y); y = 1`). Strictly stronger than
  // maybe_unbound, and a compile error in EVERY environment: there is
  // no execution on which the program is correct.
  unsigned int definitely_unbound : 1;
  unsigned int is_default_arg : 1;  // Sym is a default argument
  unsigned int is_exact_match : 1;  // must_specialize/implement is must_BE_EXACT
  unsigned int is_module : 1;       // Sym is a module
  unsigned int is_fun : 1;          // Sym is a function
  unsigned int is_symbol : 1;       // Sym is a user level symbol
  unsigned int is_pattern : 1;      // Sym is a pattern
  unsigned int is_rest : 1;         // Sym is a rest (vararg) parameter
  unsigned int is_generic : 1;      // Sym is a generic parameter
  unsigned int is_external : 1;     // Sym is "external", so constraints are type
  unsigned int is_this : 1;         // Sym is "this" (member function "target")
  unsigned int is_fake : 1;         // Sym not necessary at run time
  unsigned int is_async : 1;        // Sym is an async function
  unsigned int is_generator : 1;    // Sym is a generator function (body
                                     // contains yield); compiled as a
                                     // C++20 coroutine like is_async, but
                                     // driven by __next__ instead of an
                                     // event loop -- see issues/014.
  unsigned int is_static_method : 1;  // fun Sym: class-scope function with NO
                                      // receiver (Python @staticmethod / C++-
                                      // style static). Stored as a prototype
                                      // field like any method, but reads
                                      // through an instance must flow the raw
                                      // function value UNBOUND (P_prim_period's
                                      // bare-value rule) instead of binding
                                      // the receiver.
  unsigned int is_class_value_name : 1;  // symbol: some class defines this name as a value (value_attrs)
  unsigned int is_closure_class : 1;  // class of the instances that carry a function's captured variables
  unsigned int is_class_method : 1;   // fun Sym: Python @classmethod -- first
                                      // formal receives the CLASS value the
                                      // call was made through, not an instance.

  unsigned int intent : 2;  // Sym is "in", "inout", or "out"

  unsigned int is_meta_type : 1;    // Sym is class of class
  unsigned int is_unique_type : 1;  // Sym is a type with a unique (single) member (nil)
  unsigned int is_value_type : 1;   // Sym is a value type
  unsigned int is_system_type : 1;  // Sym is a system type (don't add it to the
                                    // hiearchy)
  unsigned int is_union_type : 1;   // Sym is a union

  unsigned int is_structure : 1;  // Sym is a structure (C compatibility)
  unsigned int is_vector : 1;     // Homogenous type (->element only)
  unsigned int unset_analyzed : 1;  // issues/219: construction_set_fields is the answer

  unsigned int fun_returns_value : 1;  // used by analysis.cpp
  unsigned int live : 1;               // used by if1.cpp
  unsigned int can_raise : 1;  // pyc frontend (issue 011): fun Sym transitively
                                // (directly, or via a resolved plain-call edge)
                                // reaches a raise/assert -- gates whether a call
                                // site needs a post-call pending-exception check
                                // at all. Conservative: an unresolvable callee
                                // (method dispatch, builtin, constructor, a
                                // variable holding a callable) forces this true
                                // on the CALLER, since it can't be disproven.
                                // Computed BEFORE FA runs (syntactic call graph);
                                // see Fun::can_raise for the precise, post-FA
                                // refinement that also handles method dispatch.
  unsigned int direct_raise : 1;  // pyc frontend (issue 011): this fun Sym's OWN
                                   // IF1 body contains a raise/assert (set directly
                                   // at build_if1 time, not syntactically inferred).
                                   // Seeds Fun::can_raise's post-FA fixed point --
                                   // every Fun clone of this Sym shares the same
                                   // IF1 body, so the bit is clone-invariant.

  unsigned int type_kind : 4;
  unsigned int num_kind : 3;   // Sort of number class
  unsigned int num_index : 3;  // Precision of number class

  unsigned int clone_methods_per_cs : 1;  // class Sym: split method EntrySets per
                                           // receiver CreationSet as a PRECISION
                                           // move (no violation needed) -- set by
                                           // the frontend for classes whose ctor
                                           // params are clone_for_constants, so
                                           // per-constant instance CSs keep their
                                           // field constants foldable inside
                                           // methods (ifa/issues/045, motivated
                                           // by 040's range/__pyc_more__ trace).
  unsigned int clone_for_constants : 1;  // analysis should attempt to make this
                                         // a constant
  unsigned int dispatch_types_built : 1;
  unsigned int type_live : 1;

  BasicSym();
};

class Sym : public BasicSym {
 public:
  cchar *constant;  // string representing constant value
  Immediate imm;    // constant and folded constant immediate values

  unsigned int size;       // size as immediate (i.e. references == sizeof(void*))
  unsigned int alignment;  // alignment as immediate (i.e. references ==
                           // __alignof__(void*))

  Scope *scope;        // used in ast.cpp              *fun* *type* *module*
  LabelMap *labelmap;  // used by ast.cpp              *fun*

  Vec<Sym *> generic_args;

  Vec<Sym *> has;          // sub variables/members/fun args *fun* *type*
  Vec<cchar *> has_names;  // optional names of has fields *tuples*

  Fun *fun;    // used by fa.cpp               *fun*
  Code *code;  // for functions, Code          *fun*
  Sym *self;   // self variable for the function *fun*
  Sym *ret;    // return value of functions    *fun*
  Sym *cont;   // continuation (function returning ret) *fun*
  // An EXPORTED function: code outside the program calls it (a callback, a
  // library entry point), under this C name, with these declared types for
  // each formal after the closure and for the result (null: no result).
  // FA roots it as an outside caller; codegen emits the entry point. See
  // ifa/issues/212.                                        *fun*
  cchar *export_name;
  Vec<Sym *> export_args;
  Sym *export_ret;

  Sym *instantiates;
  Map<Sym *, Sym *> substitutions;

  MType *match_type;            // used by pattern.cpp          *type*
  AType *abstract_type;         // used by fa.cpp               *type*
  Vec<CreationSet *> creators;  // used by fa.cpp               *type*

  Vec<Sym *> specializes;  // declared superclasses        *type*
  Vec<Sym *> includes;     // included code                *type*
  Vec<Sym *> implements;   // declared supertypes          *type*
  Vec<Sym *> isa;          // transitive sum type elements *type*

  Sym *alias;      // alias of type                *type*
  Sym *init;       // for modules & classes (default init function) *type*
  Sym *meta_type;  // meta type and inverse ptr    *type*
  Sym *element;    // element type for aggregates  *type*

  Vec<Sym *> implementors;    // used by fa.cpp, implementors *type*
  Vec<Sym *> specializers;    // used by fa.cpp, specializers *type*
  Vec<Sym *> dispatch_types;  // used by fa.cpp, pattern.cpp  *type*

  Vec<cchar *> match_args;  // pyc frontend (issues/023): class-body
                            // `__match_args__ = (...)` literal, read back
                            // at compile time to map positional class-
                            // pattern args (`case Point(0, 0):`) to
                            // attribute names           *type*

  Vec<cchar *> clone_elides_fields;  // pyc frontend (issues/078): set ONLY
                            // on a class's prototype Sym (`cls->self`).
                            // Field names this class's own __init__
                            // unconditionally overwrites (proven by a
                            // static, pre-FA AST check -- see
                            // compute_init_elidable_fields in
                            // python_ifa_build_syms.cc) before any
                            // instance is observable. fa.cc's
                            // structural_assignment consults this to
                            // skip copying these fields when cloning
                            // FROM this exact Sym -- which can only ever
                            // be the one sym_clone(proto, t) PNode
                            // gen_class_pyda synthesizes in __new__,
                            // never a user clone() call (the prototype
                            // Sym is never reachable from Python
                            // source). Does NOT affect this class's OWN
                            // field (still seeded normally by the
                            // class-body statement), so subclass
                            // prototype-inheritance copies and direct
                            // `ClassName.attr` reads are unaffected --
                            // see issue 078's "Attempt 1" for why that
                            // distinction matters.      *type*

  // issues/219: set ONLY on a user class's prototype Sym (`cls->self`) by
  // the frontend: the fields every instance holds once construction
  // returns (class attributes, and fields __init__ assigns on every path
  // before `self` escapes). Any other field may be read unset, and a read
  // of it raises AttributeError. Empty with unset_analyzed clear: not
  // analysed (a library class), every field treated as set.   *type*
  Vec<cchar *> construction_set_fields;
  // issues/219: on the same prototype, the class's own attributes (its MRO's
  // class-body members: methods, class data), which the class VALUE has
  // (`hasattr(C, "m")`); instance fields are not among them.   *type*
  Vec<cchar *> class_attrs;
  // pyc issues/250: on the same prototype, the names whose definition in the
  // class (its MRO's first) is a VALUE the class body computes, not a method:
  // a read gets what the slot holds and is never dispatched to a method of
  // that name. For those in bound_value_attrs no instance stores its own, so
  // a function there was found on the class and binds the receiver.   *type*
  Vec<cchar *> value_attrs, bound_value_attrs;

  void *temp;  // algorithmic temp             *type*
  llvm::Type *llvm_type;
  llvm::DIType *llvm_type_di_cache; // Cache for debug information type

  Sym();

  Sym *scalar_type();  // scalar inheritted from or NULL
  Sym *coerce_to(Sym *);
  cchar *pathname();
  int column();
  int line();
  int source_line();  // squelch line numbers builtins
  cchar *filename();
  Sym *clone();
  cchar *has_name(int i);

  void copy_values(Sym *);

  void inherits_add(Sym *);
  void must_implement_and_specialize(Sym *);

  void convert_constant_string_to_immediate();

  Sym *copy();
  int imm_int(int *);
};

// Content-based hashing for `Vec<Sym*>::set_add` / `set_in`. The
// `id` field comes from BasicSym and is monotonically assigned at
// construction, so iteration order is deterministic across runs
// (see ifa/notes/004).
template <> struct PointerHash<Sym *> {
  static uintptr_t hash(Sym *c) { return c ? (uintptr_t)c->id : 0; }
};


Sym *unalias_type(Sym *s);

// ifa/issues/096 (extends closed/077): shared by both codegen backends
// (python_ifa_main.cc's c_call_codegen for C, cg_emit_llvm.cc's
// emit_send_primitive for LLVM) so a __pyc_c_call__ site's declared
// argument type vs. the actual resolved type -- a real, unsafe
// mismatch (e.g. a salvage-degraded `_CG_any` reaching a call that
// declares `str`) vs. one of the two categories 077 found aren't real
// mismatches (a bare `Type_ALIAS` declared type like `int`; two
// numeric types of different width/precision) -- is judged identically
// by both, rather than each backend rediscovering the same false
// positives independently.
bool c_call_arg_type_mismatch(Sym *declared, Sym *actual);

void convert_constant_to_immediate(Sym *sym);
int compar_syms(const void *ai, const void *aj);  // for use with qsort
Sym *size_constant(int n);
Sym *int32_constant(int n);
Sym *int64_constant(int n);
Sym *imm_constant(Immediate &imm, Sym *t);
void pp(Sym *);

#endif
