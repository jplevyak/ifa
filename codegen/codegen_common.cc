#include <time.h>
#include <map>
#include <algorithm>
#include <climits>
#include <functional>
#include <vector>
#include <set>
#include <tuple>
#include <string>
// SPDX-License-Identifier: BSD-3-Clause
//
// See `codegen_common.h` for the header-level contract.

#include "ifadefs.h"

#include "builtin.h"
#include "codegen_common.h"
#include "clone.h"
#include "fa.h"
#include "fail.h"
#include "fun.h"
#include "pattern.h"
#include "pnode.h"
#include "sym.h"
#include "var.h"

#include <spawn.h>
#include <sys/wait.h>
extern char **environ;

#include <cstdarg>

// -------------------------------------------------------------
// Type-name strings
// -------------------------------------------------------------

cchar *c_type(Var *v) {
  if (!v->type || !cg_get_string(v->type)) return "_CG_void";
  return cg_get_string(v->type);
}

cchar *c_type(Sym *s) {
  // Callers pass null deliberately: cg.cc's index-store path (c_prim_index_store)
  // computes `Sym *e = t && t->element ? t->element->type : nullptr` and
  // hands the result straight here, so null means "this container has no
  // element type" -- which is exactly the `_CG_void` the `!s->type` case
  // below already returns. Without this the pairing segfaults on any
  // untyped element, which is how ifa/135 turned an FA imprecision on
  // sudoku3 into a compiler crash (c_type(s=0x0), cg.cc:1083) instead of
  // a diagnostic.
  if (!s || !s->type || !cg_get_string(s->type)) return "_CG_void";
  return cg_get_string(s->type);
}

cchar *num_string(Sym *s) {
  switch (s->num_kind) {
    default:
      assert(!"case");
    case IF1_NUM_KIND_UINT:
      switch (s->num_index) {
        case IF1_INT_TYPE_1:
          return "_CG_bool";
        case IF1_INT_TYPE_8:
          return "_CG_uint8";
        case IF1_INT_TYPE_16:
          return "_CG_uint16";
        case IF1_INT_TYPE_32:
          return "_CG_uint32";
        case IF1_INT_TYPE_64:
          return "_CG_uint64";
        default:
          assert(!"case");
      }
      break;
    case IF1_NUM_KIND_INT:
      switch (s->num_index) {
        case IF1_INT_TYPE_1:
          return "_CG_bool";
        case IF1_INT_TYPE_8:
          return "_CG_int8";
        case IF1_INT_TYPE_16:
          return "_CG_int16";
        case IF1_INT_TYPE_32:
          return "_CG_int32";
        case IF1_INT_TYPE_64:
          return "_CG_int64";
        default:
          assert(!"case");
      }
      break;
    case IF1_NUM_KIND_FLOAT:
      switch (s->num_index) {
        case IF1_FLOAT_TYPE_32:
          return "_CG_float32";
        case IF1_FLOAT_TYPE_64:
          return "_CG_float64";
        case IF1_FLOAT_TYPE_128:
          return "_CG_float128";
        default:
          assert(!"case");
          break;
      }
      break;
  }
  fail("num_string: unhandled num_kind %d num_index %d", s->num_kind, s->num_index);
  return 0;
}

// -------------------------------------------------------------
// ifa/201: the representation oracle
// -------------------------------------------------------------

// The builtin types, and each builtin primitive by its meta type. clone.cc
// gives a container group its own COPY of a builtin's type sym (`list` ->
// a new `list`, ifa/124); a copy keeps the builtin's meta type, which is
// how it is recognised as the same class and so the same representation.
static Vec<Sym *> cg_builtin_type_set;
static Map<Sym *, Sym *> cg_builtin_primitive_of_meta;

void cg_name_builtin_types(FA *fa) {
  cg_builtin_type_set.clear();
  cg_builtin_primitive_of_meta.clear();
#define S(_n)                                         \
  {                                                   \
    Sym *b = if1_get_builtin(fa->pdb->if1, #_n);      \
    cg_set_string(b, "_CG_" #_n);                     \
    cg_builtin_type_set.set_add(b);                   \
  }
#include "builtin_symbols.h"
#undef S
  for (Sym *b : cg_builtin_type_set)
    if (b && b->type_kind == Type_PRIMITIVE && !b->num_kind && b->meta_type)
      cg_builtin_primitive_of_meta.put(b->meta_type, b);
}

CGRepr cg_repr(Sym *t) {
  const CGRepr untyped = {CGRepr::UNTYPED, 8}, pointer = {CGRepr::POINTER, 8};
  if (!t) return untyped;
  switch (t->num_kind) {
    case IF1_NUM_KIND_UINT:
    case IF1_NUM_KIND_INT:
      switch (t->num_index) {
        case IF1_INT_TYPE_1:
        case IF1_INT_TYPE_8: return {CGRepr::INT, 1};
        case IF1_INT_TYPE_16: return {CGRepr::INT, 2};
        case IF1_INT_TYPE_32: return {CGRepr::INT, 4};
        default: return {CGRepr::INT, 8};
      }
    case IF1_NUM_KIND_FLOAT:
      switch (t->num_index) {
        case IF1_FLOAT_TYPE_32: return {CGRepr::FLOAT, 4};
        case IF1_FLOAT_TYPE_128: return {CGRepr::FLOAT, 16};
        default: return {CGRepr::FLOAT, 8};
      }
    default: break;
  }
  if (t->is_symbol) return pointer;
  // A function value is a function pointer when its function is emitted. One
  // with no emitted body has no such type: its value is only an identity.
  if (t->fun) return t->fun->live ? pointer : untyped;
  // `{None, T}` is T for a pointer T, which takes null for None. A numeric
  // scalar T has no spare value, so it is T and a None flag (issues/048),
  // laid out as a struct of the two: twice T's width with the padding.
  if (Sym *s = cg_nil_scalar(t)) return {CGRepr::NIL_SCALAR, (unsigned char)(2 * cg_repr(s).width)};
  if (t->type_kind == Type_SUM && t->has.n == 2 && (t->has[0] == sym_nil_type || t->has[1] == sym_nil_type))
    return cg_repr(t->has[0] == sym_nil_type ? t->has[1] : t->has[0]);
  if (t == sym_void || t == sym_void_type || t == sym_any) return untyped;
  if (cg_builtin_type_set.set_in(t)) return pointer;
  switch (t->type_kind) {
    case Type_RECORD:
    case Type_FUN: return t->has.n ? pointer : untyped;
    case Type_PRIMITIVE:
      if (Sym *b = t->meta_type ? cg_builtin_primitive_of_meta.get(t->meta_type) : nullptr) return cg_repr(b);
      return untyped;
    default: return untyped;  // any other union: a pointer-sized cell
  }
}

cchar *cg_record_stride_read_refusal(Sym *t, Sym *e) {
  if (!t || !e) return nullptr;
  Vec<Sym *> recs;
  if (t->type_kind == Type_RECORD)
    recs.add(t);
  else if (t->type_kind == Type_SUM)
    for (Sym *m : t->has)
      if (m && m->type_kind == Type_RECORD) recs.add(m);
  if (!recs.n) return nullptr;
  bool involved = cg_nil_scalar(e) != nullptr;
  for (Sym *r : recs)
    for (Sym *f : r->has)
      if (f && cg_nil_scalar(f->type)) involved = true;
  if (!involved) return nullptr;
  int w = cg_repr(e).width;
  for (Sym *r : recs)
    for (Sym *f : r->has)
      if (f && f->type && cg_repr(f->type).width != w)
        return "a tuple read at a run-time position whose fields differ in width: a {None, number} position "
               "is wider than the others, so the read cannot address it as an array (ifa/issues/217)";
  return nullptr;
}

Sym *cg_union_record_field_plan(Sym *t, int k) {
  if (!t || t->type_kind != Type_SUM || !t->has.n || k < 0) return nullptr;
  Sym *r0 = t->has[0];
  for (Sym *m : t->has) {
    if (!m || m->type_kind != Type_RECORD || m->is_vector || k >= m->has.n) return nullptr;
    if (cg_has_classtag(m) != cg_has_classtag(r0)) return nullptr;
    for (int j = 0; j <= k; j++) {
      Sym *a = m->has[j] ? m->has[j]->type : nullptr, *b = r0->has[j] ? r0->has[j]->type : nullptr;
      if (!a || !b) return nullptr;
      if (cg_repr(a).width != cg_repr(b).width || a->alignment != b->alignment) return nullptr;
      // At `k`, one C type, or two pointers (None beside a str): the read
      // casts to its destination either way.
      if (j == k && a != b && !(cg_repr(a).pointer_like() && cg_repr(b).pointer_like()) &&
          (!a->cg_string || !b->cg_string || strcmp(a->cg_string, b->cg_string)))
        return nullptr;
    }
  }
  return r0;
}

Sym *cg_nil_scalar(Sym *t) {
  if (!t || t->type_kind != Type_SUM || t->has.n != 2) return nullptr;
  Sym *s = t->has[0] == sym_nil_type ? t->has[1] : t->has[1] == sym_nil_type ? t->has[0] : nullptr;
  return s && s->num_kind ? s : nullptr;
}

bool cg_voidish(Sym *t) { return t == sym_nil_type || cg_repr(t).untyped(); }

// The void and nil values are named differently by each frontend: pyc types
// `sym_void` as `sym_void_type`, while the V prelude's `void : 0` makes
// `sym_void` its own type, and its value's CreationSet then carries
// `sym_void->meta_type`. Any of those is the unit, not a pointer. The meta
// type counts only for a self-typed value: pyc's `sym_nil->meta_type` is
// `type(None)`, a real object.
bool repr_is_unit(Sym *s) {
  if (!s) return false;
  if (s == sym_nil_type || s == sym_void_type) return true;
  for (Sym *u : {sym_void, sym_nil})
    if (u && (s == u || s == u->type || (u->type == u && s == u->meta_type))) return true;
  return false;
}

ATypeRepr atype_repr(AType *t) {
  ATypeRepr r;
  if (!t) return r;
  Vec<Sym *> basics, numerics;
  for (CreationSet *cs : *t) {
    if (!cs || !cs->sym) continue;
    Sym *ty = cs->sym->type;
    if (repr_is_unit(cs->sym) || repr_is_unit(ty)) {
      r.unit = true;
      continue;
    }
    if (Sym *b = ty ? to_basic_type(ty) : nullptr) {
      basics.set_add(b);
      if (b->num_kind) numerics.set_add(b);
    } else
      ++r.objects;
  }
  r.basics = basics.set_count();
  r.numerics = numerics.set_count();
  return r;
}

int cg_member_width(Sym *s, int i, CGRepr *r) {
  if (!s || i < 0 || i >= s->has.n || !s->has[i]) return -2;  // not emitted
  if (!s->has[i]->type) return 0;                             // `char eN[0]`
  CGRepr m = cg_repr(s->has[i]->type);
  if (r) *r = m;
  return m.width;
}

// -------------------------------------------------------------
// Closure / dispatch helpers
// -------------------------------------------------------------

// See codegen_common.h.
Sym *cg_tag_family(Sym *t) {
  if (t && t->creators.n && t->creators[0] && t->creators[0]->sym) return t->creators[0]->sym;
  return t;
}

// ifa/206 step 2: family -> its concrete types, for a family whose clones
// carry their own tags (cg_plan_concrete_tags).
static Map<Sym *, Vec<Sym *> *> cg_split_tag_families;

cchar *cg_tag_name(Sym *t) {
  Sym *f = cg_tag_family(t);
  char buf[256];
  if (f && cg_split_tag_families.get(f))
    snprintf(buf, sizeof(buf), "_CG_type_%s_%d_%d", t && t->name ? t->name : "anon", f->id, t ? t->id : 0);
  else
    snprintf(buf, sizeof(buf), "_CG_type_%s_%d", t && t->name ? t->name : "anon", f ? f->id : 0);
  return dupstr(buf);
}

Sym *cg_class_value_of(Sym *s) {
  if (s && s->is_meta_type) s = s->meta_type;
  if (!s || s->type_kind != Type_RECORD || s->is_system_type || !s->name || s->is_vector) return nullptr;
  Sym *f = cg_tag_family(s);
  if (!f || f->is_system_type || f == sym_tuple || f == sym_list) return nullptr;
  // issues/220: a class whose instances are tuples (a NamedTuple) is a class
  // like any other; a tuple clone or a builtin tuple object is not.
  if (sym_tuple->specializers.set_in(f) && !(f->self && f->self != f)) return nullptr;
  return f;
}

Sym *cg_builtin_class_named(Var *v) {
  if (!v) return nullptr;
  if (v->type && v->type->is_meta_type) return v->type->meta_type;
  // `print(int)`: the Var names the class, and is typed by it.
  Sym *s = unalias_type(v->sym);
  return s && s->type_kind != Type_NONE && !s->is_constant && s->meta_type && s->name ? s : nullptr;
}

int cg_builtin_class_id(Var *v) {
  if (!v || !v->sym) return 0;
  Sym *s = unalias_type(v->sym);
  if (!s) return 0;
  bool names_class = s->is_meta_type || (s->type_kind != Type_NONE && s->meta_type && v->type &&
                                         (v->type->is_meta_type || unalias_type(v->type) == s));
  if (!names_class) {
    s = get_constant(v);
    if (!s || !s->is_meta_type) return 0;
  }
  if (cg_class_value_of(s)) return 0;
  return cg_builtin_class_id_of(s->is_meta_type && s->meta_type ? s->meta_type : s);
}

int cg_builtin_class_id_of(Sym *cls) { return 2 * cls->id + 1; }

Fun *cg_value_fun(Fun *f) {
  if (!f) return f;
  while (f->wraps) f = f->wraps;
  return f->sym && f->sym->fun ? f->sym->fun : f;
}

Sym *cg_class_arm_of(Sym *m) {
  if (!m || !m->is_meta_type) return nullptr;
  if (Sym *c = cg_class_value_of(m)) return c;
  return m->meta_type;
}

Sym *cg_make_kind(PNode *n) {
  Sym *k = n->rvals[2]->sym;
  if (k->is_meta_type && k->meta_type) return k->meta_type;  // the value, propagated as a constant
  if (k->type_kind != Type_NONE) return k;
  Sym *t = n->rvals[2]->type;
  if (t && t->type_kind == Type_SUM)
    for (Sym *m : t->has)
      if (m && m->is_meta_type) {
        t = m;
        break;
      }
  return t && t->is_meta_type && t->meta_type ? t->meta_type : k;
}

cchar *cg_class_object_name(Sym *cls) {
  Sym *f = cg_tag_family(cls);
  char buf[256];
  snprintf(buf, sizeof(buf), "_CG_class_%s_%d", f && f->name ? f->name : "anon", f ? f->id : 0);
  return dupstr(buf);
}

Sym *cg_typeof_plan(Sym *xtype, bool *by_tag, cchar **why) {
  *by_tag = false;
  *why = nullptr;
  Vec<Sym *> members;
  if (xtype && xtype->type_kind == Type_SUM) {
    for (Sym *m : xtype->has) if (m) members.add(m);
  } else if (xtype)
    members.add(xtype);
  Sym *one = nullptr;
  bool tagged = true;
  for (Sym *m : members) {
    Sym *c = cg_class_value_of(m);
    if (!c) {
      *why = m == sym_nil_type ? "type(None) has no class object yet" : "a builtin type has no class object yet";
      return nullptr;
    }
    if (!cg_has_classtag(m)) tagged = false;
    if (one && one != c) one = (Sym *)-1;
    else if (!one) one = c;
  }
  if (!one) {
    *why = "the argument has no type";
    return nullptr;
  }
  if (one != (Sym *)-1) return one;
  if (!tagged) {
    *why = "an instance of a class with no class tag";
    return nullptr;
  }
  *by_tag = true;
  return nullptr;
}

Sym *cg_class_name_plan(Var *cv, bool *dynamic, cchar **why) {
  *dynamic = false;
  *why = nullptr;
  // A Var that names a class (`C.__name__`) has the class's record as its
  // type, like an instance would: its Sym says it is the class.
  if (cv && cv->sym && cv->sym->type_kind == Type_RECORD)
    if (Sym *c = cg_class_value_of(cv->sym)) return c;
  Sym *ctype = cv ? cv->type : nullptr;
  Vec<Sym *> members;
  if (ctype && ctype->type_kind == Type_SUM) {
    for (Sym *m : ctype->has) if (m) members.add(m);
  } else if (ctype)
    members.add(ctype);
  Sym *one = nullptr;
  for (Sym *m : members) {
    Sym *c = m->is_meta_type ? cg_class_value_of(m) : nullptr;
    if (!c) {
      *why = m->is_meta_type ? "a builtin class has no class object yet" : "the value is not a class";
      return nullptr;
    }
    if (one && one != c) *dynamic = true;
    if (!one) one = c;
  }
  if (!one) *why = "the argument has no type";
  return *dynamic ? nullptr : one;
}

bool cg_tag_is_concrete(Sym *t) { return t && cg_has_classtag(t) && cg_split_tag_families.get(cg_tag_family(t)); }

void cg_tag_family_members(Sym *t, Vec<Sym *> &out) {
  Vec<Sym *> *ms = t ? cg_split_tag_families.get(cg_tag_family(t)) : nullptr;
  if (!ms) {
    out.add(t);
    return;
  }
  for (Sym *m : *ms) out.add(m);
  if (!ms->in(t)) out.add(t);  // not stamped anywhere, but named: test it too
}

bool cg_has_classtag(Sym *s) {
  if (!(s && s->type_kind == Type_RECORD && !s->is_system_type && s->name && s->has.n && !s->is_vector &&
        !sym_tuple->specializers.set_in(s) && !(s->creators.n && s->creators[0]->sym == sym_list)))
    return false;
  // Tuple clones aren't always in sym_tuple->specializers; identify
  // them structurally: element records have only UNNAMED fields,
  // while class records always carry named fields/methods.
  for (Sym *h : s->has) if (h && h->name) return true;
  return false;
}

// See codegen_common.h.
int cg_isinstance_tag_targets(PNode *pn, Sym *cls_type, Vec<Sym *> &concrete) {
  // A builtin class reaches here as its meta Sym (`list` the value); the
  // type whose implementors are the instances is its meta_type.
  if (cls_type->is_meta_type && cls_type->meta_type) cls_type = cls_type->meta_type;
  for (Sym *impl : cls_type->implementors)
    if (impl && cg_has_classtag(impl)) concrete.add(impl);
  Sym *t = pn->rvals.n >= 3 ? pn->rvals[2]->type : nullptr;
  Vec<Sym *> members;
  if (t && t->type_kind == Type_SUM) {
    for (Sym *m : t->has) if (m) members.add(m);
  } else if (t)
    members.add(t);
  if (!members.n) return -1;
  // A member is an instance when it, or the class it was cloned from (or its
  // CreationSet's class type), is an implementor -- clones are not in the
  // implementor set themselves.
  auto is_instance = [&](Sym *m) {
    Sym *fam = cg_tag_family(m);
    if (m == cls_type || fam == cls_type || cls_type->implementors.in(m) || cls_type->implementors.in(fam) ||
        (fam && fam->type && cls_type->implementors.in(fam->type)))
      return true;
    // A numeric class names its implementors by their alias (`int`), and a
    // value's concrete type is what the alias stands for (`int64`): reached
    // by a `{None, int}` operand (issues/048), which FA cannot fold.
    if (m->num_kind)
      for (Sym *impl : cls_type->implementors)
        if (impl && unalias_type(impl) == m) return true;
    return false;
  };
  int yes = 0, untagged_yes = 0;
  Sym *culprit = nullptr;
  for (Sym *m : members)
    if (is_instance(m)) {
      ++yes;
      if (!cg_has_classtag(m)) {
        ++untagged_yes;
        culprit = m;
      } else if (!concrete.in(m)) {
        concrete.add(m);
      }
    }
  if (yes == members.n) return 1;
  if (!yes) return 0;
  // {None, T...} with every T an instance: None is the null pointer (the
  // nullable representation, ifa/164), so the answer is `x is not None`
  // and needs no tag, even for an untagged T such as str. msp_ss's
  // `bauratetable[self.cpu]` with cpu {None, str} reaches str.__eq__'s
  // `isinstance(x, str)` this way.
  int nils = 0;
  for (Sym *m : members)
    if (m == sym_nil_type) ++nils;
  if (nils && yes + nils == members.n) return 2;
  if (untagged_yes) {
    std::string un;
    for (Sym *m : members) {
      if (!un.empty()) un += ", ";
      un += m->name ? m->name : "?";
    }
    codegen_fail(pn,
                 "isinstance(x, %s) cannot be decided at run time: x is {%s}, and '%s' carries no class tag to test. "
                 "pyc refuses it rather than fold the test to False (issues/173)",
                 cls_type->name ? cls_type->name : "?", un.c_str(), culprit->name ? culprit->name : "?");
  }
  return -1;
}

// The class types a class operand names: the class itself, or every class
// in a tuple of them (its members' types), recursively.
static bool cg_is_tuple_type(Sym *t);
static void isinstance_class_types(Sym *cls, Sym *t, Vec<Sym *> &out, int depth) {
  if (t && cg_is_tuple_type(t) && depth < 8) {
    for (Sym *h : t->has)
      if (h) isinstance_class_types(h->type, h->type, out, depth + 1);
    return;
  }
  if (!cls) return;
  // The second argument is usually the concrete class Sym itself (a raw
  // send built at the call site); only a value-vs-type split needs the
  // meta hop (cg.cc's long note on this).
  out.add((cls->type_kind == Type_RECORD && cls->has.n) ? cls : cls->meta_type ? cls->meta_type : cls);
}

// See codegen_common.h.
void cg_isinstance_class_arms(PNode *pn, Vec<Sym *> &metas) {
  Sym *t = pn->rvals.n >= 4 && pn->rvals[3] ? pn->rvals[3]->type : nullptr;
  if (!t || t->type_kind != Type_SUM) return;
  bool one_kind = true;
  Vec<Sym *> ms;
  for (Sym *m : t->has)
    if (m && !ms.in(m)) ms.add(m), one_kind = one_kind && m->is_meta_type;
  if (ms.n < 2) return;
  if (!one_kind)
    codegen_fail(pn, "isinstance: the second argument may be a class or something else, which is not supported "
                     "(issues/258)");
  for (Sym *m : ms) metas.add(m);
}

// See codegen_common.h.
int cg_isinstance_plan(PNode *pn, bool &nil_test, bool &guard_null, Vec<Sym *> &concrete, Sym *meta) {
  nil_test = false;
  guard_null = false;
  if (Sym *t = pn->rvals[2]->type) {
    if (t == sym_nil_type) guard_null = true;
    else if (t->type_kind == Type_SUM)
      for (Sym *m : t->has) if (m == sym_nil_type) guard_null = true;
  }
  Vec<Sym *> classes;
  Var *rv = pn->rvals[3];
  if (meta)
    isinstance_class_types(meta, meta, classes, 0);
  else
    isinstance_class_types(rv->sym, rv->type, classes, 0);
  bool runtime = false;
  for (Sym *cls_type : classes) {
    Vec<Sym *> c;
    int d = cg_isinstance_tag_targets(pn, cls_type, c);
    if (d == 1) return 1;
    // Every member but None is an instance of this class, so of the
    // tuple too: the answer is `x is not None`, whatever the others say.
    if (d == 2) nil_test = true;
    else if (d < 0 && c.n) {
      runtime = true;
      for (Sym *m : c) if (!concrete.in(m)) concrete.add(m);
    }
  }
  if (nil_test) {
    concrete.clear();
    return -1;
  }
  return runtime ? -1 : 0;
}

// See codegen_common.h.
int cg_issubclass_plan(PNode *pn, Vec<Sym *> &subclasses, cchar **why) {
  *why = nullptr;
  auto class_of = [](Sym *s) { return s && s->is_meta_type && s->meta_type ? s->meta_type : s; };
  Var *cv = pn->rvals[2], *bv = pn->rvals[3];
  Vec<Sym *> members, bases;
  if (Sym *t = cv->type) {
    if (t->type_kind == Type_SUM) {
      for (Sym *m : t->has) if (m) members.add(m);
    } else
      members.add(t);
  }
  if (bv->type && bv->type->type_kind == Type_SUM) {
    *why = "the second argument may be one of several classes";
    return -1;
  }
  isinstance_class_types(bv->sym, bv->type, bases, 0);
  int no = 0;
  for (Sym *m : members) {
    if (!m->is_meta_type && !(cv->sym && cv->sym->type_kind == Type_RECORD)) {
      *why = m == sym_nil_type ? "the first argument may be None" : "the first argument may not be a class";
      return -1;
    }
    Sym *c = class_of(m);
    bool yes = false;
    for (Sym *b : bases)
      if (class_of(b)->implementors.in(c)) yes = true;
    if (yes)
      subclasses.add(c);
    else
      ++no;
  }
  if (!members.n) *why = "the first argument has no type";
  return !subclasses.n ? 0 : !no ? 1 : -1;
}

// See codegen_common.h.
void cg_fail_unrepresentable_container_union(Sym *outer, Sym *fn_sym, cchar *path, int line) {
  char un[512];
  un[0] = 0;
  if (outer && outer->type_kind == Type_SUM && outer->has.n) {
    int off = 0;
    off += snprintf(un + off, sizeof(un) - off, "{");
    for (int i = 0; i < outer->has.n && off < (int)sizeof(un) - 8; i++) {
      Sym *m = outer->has[i];
      off += snprintf(un + off, sizeof(un) - off, "%s%s", i ? ", " : "", m && m->name ? m->name : "?");
    }
    snprintf(un + off, sizeof(un) - off, "}");
  } else
    snprintf(un, sizeof(un), "'%s'", outer && outer->name ? outer->name : "?");

  // Deliberately no file:line when the only location available is the
  // BUILTIN's -- `__pyc__.py:1155`, where `__add__` is defined. Printing
  // it reads as "the bug is in the library", which sent at least one
  // investigation the wrong way. The user's own line is already named by
  // the FA warning that precedes this ("illegal primitive argument type
  // 'x'"), so no location beats a misleading one.
  bool in_builtin = path && strstr(path, "__pyc__");
  cchar *fname = fn_sym && fn_sym->name ? fn_sym->name : "?";
  // The condition here is `!t->element`: a receiver with NO element channel
  // reached a container method's `sizeof_element`. That is not necessarily a
  // {container, scalar} union, and saying so misdirects the reader --
  // measured on pystone, where the receiver is a bare `int64` and the old
  // text asserted a union that does not exist ("a variable holding 'int64'
  // has no representation", which is self-contradicting: one type always has
  // a representation). Report what is actually known, and separate the two
  // cases, because they have different causes:
  //
  //   union of container and scalar -> genuinely unrepresentable (issues/018)
  //   single non-container          -> a RESOLUTION defect; the receiver is
  //                                    not a container and should never have
  //                                    reached this method
  bool is_union = outer && outer->type_kind == Type_SUM && outer->has.n;
  cchar *loc_pfx = (in_builtin || !path) ? "" : "%s:%d: ";
  (void)loc_pfx;
  if (is_union) {
    if (in_builtin || !path)
      fail("a variable holding %s has no representation: '%s' resolved to the CONTAINER method, whose receiver "
           "may be a scalar. pyc does not box, so a {container, scalar} union cannot be represented "
           "(issues/018)",
           un, fname);
    else
      fail("%s:%d: a variable holding %s has no representation: '%s' resolved to the CONTAINER method, whose "
           "receiver may be a scalar. pyc does not box, so a {container, scalar} union cannot be represented "
           "(issues/018)",
           path, line, un, fname);
  } else {
    if (in_builtin || !path)
      fail("receiver %s is not a container but '%s' resolved to the CONTAINER method (it has no element "
           "channel, so sizeof_element has nothing to read). This is a call-resolution defect, not a "
           "representation gap -- see ifa/issues/137",
           un, fname);
    else
      fail("%s:%d: receiver %s is not a container but '%s' resolved to the CONTAINER method (it has no "
           "element channel, so sizeof_element has nothing to read). This is a call-resolution defect, not a "
           "representation gap -- see ifa/issues/137",
           path, line, un, fname);
  }
}

int cg_field_live(Sym *s, int i) {
  if (!s || i < 0 || i >= s->has.n) return 0;
  if (!s->has[i]->type) return 0;
  if (s->has[i]->var && !s->has[i]->var->live) return 0;
  return 1;
}

// ifa/issues/123: record every (class, slot) codegen actually EMITS an
// access for. This is the ground truth the name-based analysis was
// proxying: a call the precise call graph resolved to one target is
// emitted as a DIRECT call and touches no slot at all, so counting
// every `x.f()` as a slot read (which matching on P_prim_period
// selectors does) massively overstates what is needed.
// Reads and writes tracked separately: a slot only has to EXIST if
// something reads it. The polymorphic-slot store writes a vtable entry
// whether or not any dispatch ever goes through it, so counting a write
// as "used" makes every stored slot justify itself.
Vec<Sym *> cg_slot_use_cls;
Vec<int> cg_slot_use_idx;
Vec<int> cg_slot_use_rd;
void cg_note_slot_use(Sym *t, int i, int is_read) {
  if (!t || i < 0) return;
  for (int k = 0; k < cg_slot_use_cls.n; k++)
    if (cg_slot_use_cls.v[k] == t && cg_slot_use_idx.v[k] == i) {
      if (is_read) cg_slot_use_rd.v[k] = 1;
      return;
    }
  cg_slot_use_cls.add(t);
  cg_slot_use_idx.add(i);
  cg_slot_use_rd.add(is_read);
}

static bool clones_same_class(Fun *a, Fun *b);  // ifa/121, below
Map<Fun *, Vec<PolymorphicSlot> *> cg_new_to_val_map;

// The member of `ct` that holds method `name`'s pointer: the one a
// constructor stores into (cg_build_new_to_val_map) and a class-tag arm
// calls through (poly_dispatch_classtag_targets), asked of ONE function so
// the two cannot disagree. A class can carry two live members of one name,
// the inherited slot and its own override's: pathlib's MyPath had
// `__pyc_class_name__` at e65 (inherited, untyped in MyPath) and at e113
// (its own, typed), and with the two lookups written separately the
// constructor filled e65 while the dispatch called through e113, which was
// NULL (issues/225, under the stage-0 hoist). The function-typed member is
// the one; failing that, the first live one, unless `fn_only`.
static bool cg_is_fn_sym(Sym *x) { return x && (x->is_fun || x->fun || x->type_kind == Type_FUN); }
static bool cg_slot_is_fn(Sym *t) {
  if (!t) return false;
  if (cg_is_fn_sym(t)) return true;
  if (t->type_kind == Type_SUM && t->has.n) {
    for (Sym *x : t->has)
      if (!cg_is_fn_sym(x)) return false;
    return true;
  }
  return false;
}
// pyc issues/250: does the class of the record type `t` define `name` as a
// value (Sym::value_attrs)? `t` may be a clone's own type.
static bool cg_class_value_attr(Sym *t, cchar *name) {
  if (!t || !name || t->type_kind != Type_RECORD) return false;
  Sym *cls = t->creators.n && t->creators[0] ? t->creators[0]->sym : t;
  Sym *proto = cls->self;
  return proto && proto != cls && proto->value_attrs.set_in((char *)if1_cannonicalize_string(if1, name));
}

int cg_method_slot(Sym *ct, cchar *name, bool fn_only) {
  // The member of that name is the value, which an inherited method that a
  // constructor installs would overwrite.
  if (cg_class_value_attr(ct, name)) return -1;
  int first = -1;
  for (int k = 0; k < ct->has.n; k++) {
    if (!ct->has[k] || ct->has[k]->name != name || !cg_field_live(ct, k)) continue;
    if (cg_slot_is_fn(ct->has[k]->type)) return k;
    if (first < 0) first = k;
  }
  return fn_only ? -1 : first;
}
Vec<cchar *> poly_names;  // ifa/123: filled by cg_build_new_to_val_map, read by cg_report_slot_use

// See codegen_common.h. For each live function that appears at any
// poly call site (method name with fns->n > 1 anywhere), find its
// self-arg concrete type, discover the slot for its name in that
// type, trace the FA creation chain from that arg's AType through
// cs->defs to the creator function, and register
// creator -> (slot, fun_val). Scans ALL fun->calls entries
// (including cloned functions), catching val clones that only
// appear at monomorphic call sites within specialized callers but
// participate in vtable dispatch overall.
// ifa/206: each slot-dispatched method clone's receiver formal, as its
// call-site position, and the FA the map was built from (both read again by
// cg_check_layout_contract).
static Map<Fun *, int> cg_slot_self_rval;
static FA *cg_slot_fa = nullptr;

void cg_build_new_to_val_map(FA *fa) {
  cg_new_to_val_map.clear();
  cg_slot_self_rval.clear();
  cg_slot_fa = fa;

  // Pass 1: collect method names that appear at any poly call site.
  poly_names.clear();
  for (Fun *f : fa->funs) {
    if (!f->live) continue;
    for (int ci = 0; ci < f->calls.n; ci++) {
      if (!f->calls[ci].key) continue;
      Vec<Fun *> *fns = f->calls[ci].value;
      if (!fns || fns->n <= 1) continue;
      for (Fun *fv : *fns)
        if (fv && fv->sym && fv->sym->name) poly_names.set_add(fv->sym->name);
    }
  }

  // Pass 1.5 (issue 026): for each poly method name, which classes are
  // DIRECTLY, singularly owned by one of ITS candidates (a candidate
  // whose self formal is a single concrete Type_RECORD, not a
  // Type_SUM)? Mirrors cg.cc's/cg_emit_llvm.cc's identical pre-pass at
  // the dispatch site, for the same reason: a class with its own
  // override among the poly candidates must keep using it, even when
  // ANOTHER candidate's self formal is a union that happens to cover
  // that same class (FA imprecision on a recursive structure, not
  // genuine inheritance-sharing) -- confirmed empirically without this
  // guard (poly_dispatch_low.py, every concrete class overrides the
  // dispatched method, segfaulted: one class's union-typed self formal
  // silently stole another class's own, distinct override).
  Map<cchar *, Vec<cchar *> *> directly_owned_by_name;
  for (Fun *fv : fa->funs) {
    if (!fv->live || !fv->sym || !fv->sym->name) continue;
    if (!poly_names.set_in(fv->sym->name)) continue;
    cchar *mname = fv->sym->name;
    MPosition dap;
    dap.push(1);
    for (int pi = 0; pi < fv->sym->has.n + 2; pi++) {
      MPosition *cp = cannonicalize_mposition(dap);
      dap.inc();
      Var *argv = fv->args.get(cp);
      if (!argv || !argv->type) continue;
      Sym *csym = argv->type;
      if (csym->type_kind == Type_SUM) break;  // ambiguous -- not direct ownership
      for (int k = 0; k < csym->has.n; k++) {
        if (csym->has[k] && csym->has[k]->name == mname && cg_field_live(csym, k)) {
          Vec<cchar *> *owned = directly_owned_by_name.get(mname);
          if (!owned) {
            owned = new Vec<cchar *>();
            directly_owned_by_name.put(mname, owned);
          }
          owned->set_add(csym->name);
          break;
        }
      }
      break;
    }
  }

  // Pass 2: for every live function whose name is a poly method, find its
  // self arg, the method slot in that arg's concrete type, and register all
  // creators of self with this function.
  for (Fun *fun_val : fa->funs) {
    if (!fun_val->live || !fun_val->sym || !fun_val->sym->name) continue;
    if (!poly_names.set_in(fun_val->sym->name)) continue;
    cchar *method_name = fun_val->sym->name;
    Vec<cchar *> *owned_by_others = directly_owned_by_name.get(method_name);

    // Find the self-arg position. issue 026: a method a class INHERITS
    // rather than overrides gets a self formal typed as a Type_SUM
    // (union) Sym covering every concrete class reaching it through
    // inheritance (e.g. `Square | Shape` for `Shape.describe`, also
    // called for `Square` instances) -- its `.has` holds those MEMBER
    // TYPES, not fields, so "does this position look like self" has
    // to check either the type's own .has (single concrete class) OR
    // recurse into a Type_SUM's members (mirrors cg.cc's identical
    // fix in emit_send_call's classtag construction). The slot index
    // itself is NOT resolved here anymore -- a union's member classes
    // can have different dead-field-elision layouts (issue 026's own
    // earlier text: "leaf structs carried val at e1, Inner at e2"),
    // so it has to be looked up per concrete class below, keyed by
    // each CreationSet's own `cs->sym`, not once for the whole
    // (union-typed) self arg.
    MPosition *self_cp = nullptr;
    bool self_is_union = false;
    Sym *self_type = nullptr;  // the concrete self formal, when it isn't a union
    int direct_slot = -1;  // slot found when self ISN'T a union -- old, single-slot behavior
    {
      MPosition argp;
      argp.push(1);
      for (int pi = 0; pi < fun_val->sym->has.n + 2 && !self_cp; pi++) {
        MPosition *cp = cannonicalize_mposition(argp);
        argp.inc();
        Var *v = fun_val->args.get(cp);
        if (!v || !v->live || !v->type) continue;
        Sym *csym = v->type;
        bool from_union = csym->type_kind == Type_SUM;
        Vec<Sym *> candidates;
        if (from_union) {
          for (Sym *member : csym->has)
            if (member) candidates.add(member);
        } else {
          candidates.add(csym);
        }
        for (Sym *ccls : candidates) {
          int found_k = cg_method_slot(ccls, method_name);
          if (found_k >= 0) {
            self_cp = cp;
            self_is_union = from_union;
            if (!from_union) {
              direct_slot = found_k;
              self_type = ccls;
            }
            break;
          }
        }
      }
    }
    static int dbg_slot = getenv("IFA_DBG_POLYSLOT") ? 1 : 0;
    if (self_cp) {  // ifa/206
      cg_slot_self_rval.put(fun_val, (int)Position2int(self_cp->pos[0]));
    }
    if (!self_cp) {
      if (dbg_slot) fprintf(stderr, "[polyslot] %s: NO SELF ARG found (fun %d)\n", method_name, fun_val->id);
      continue;
    }

    // Walk every EntrySet for fun_val; look only at the self arg's AType.
    // Track specificity = sorted.n of the ES: lower means more specific.
    // When multiple val clones compete for the same (creator, slot), the
    // most-specific one (smallest sorted.n) wins — FA is conservative and
    // may include extra CSes in the self AType of less-specific clones.
    // NB `if (!es) continue`: Fun::ess is a hash-set Vec (null
    // holes) -- every sibling loop guards; this one crashed on
    // chess once the dup-aware stall guard's extra passes left
    // holes here.
    for (EntrySet *es : fun_val->ess) {
      if (!es) continue;
      AVar *self_av = nullptr;
      for (int j = 0; j < es->args.n; j++) {
        if (es->args.v[j].key == self_cp) {
          self_av = es->args.v[j].value;
          break;
        }
      }
      if (!self_av || !self_av->out) continue;
      int specificity = self_av->out->sorted.n;  // fewer CSes = more specific
      for (CreationSet *cs : self_av->out->sorted) {
        if (!cs || !cs->sym) continue;
        // A class DIRECTLY, singularly owned by a DIFFERENT candidate
        // (this fun_val's OWN self type was a union, so it doesn't
        // directly own anything itself) keeps using that candidate's
        // registration instead -- see the directly_owned_by_name
        // pre-pass comment above for why.
        if (self_is_union && owned_by_others && owned_by_others->set_in(cs->sym->name)) continue;
        // issues/118: a method clone may only implement a class's slot if
        // the class it was DECLARED on is that class or an ancestor of
        // it. FA's self AType for a clone carries every CreationSet that
        // reached it, and a degenerate union puts foreign classes in
        // there -- so on shedskin_examples/loop with a hashed dict,
        // __pyc_None_type__::__eq__ (self typed {nil, Basic_block}) won
        // Basic_block's __eq__ slot. That method is None's identity
        // compare: it answers False for every non-None argument, so a
        // dict lookup never matched its own key and the program silently
        // computed the wrong answer.
        //
        // The declared owner is the method Sym's self formal's
        // must_specialize -- the same thing assign_fun_cg_strings prints
        // as the `Class::` half of a clone's name. `object::__eq__` still
        // registers for every class, since object is everyone's ancestor;
        // an inherited method whose self is a Type_SUM still registers
        // for the members that specialize its owner (issue 026's case).
        {
          Sym *owner = (fun_val->sym->has.n > 1) ? fun_val->sym->has[1]->must_specialize : nullptr;
          if (owner && cs->sym != owner && !owner->specializers.set_in(cs->sym)) {
            if (dbg_slot)
              fprintf(stderr, "[polyslot] %s: %s is not an ancestor of %s -- not registering\n", method_name,
                      owner->name ? owner->name : "?", cs->sym->name ? cs->sym->name : "?");
            continue;
          }
        }
        // Resolve the slot for THIS concrete class. When the self arg
        // wasn't a union, keep the ORIGINAL behavior exactly (reuse
        // direct_slot, found once above) -- only a union-typed self
        // arg needs re-resolving per cs->sym, since only THEN can
        // different member classes have different dead-field-elision
        // layouts (see the comment above self_cp's search). Recomputing
        // this unconditionally regressed poly_dispatch_low.py/high.py
        // (non-union, single-class self args where every concrete
        // class already overrides the method) -- confirmed via
        // PYC_DBG_DISPATCH that neither candidate there is Type_SUM at
        // all, so the bug was purely in this slot re-resolution, not
        // the union-unpacking it was meant to fix.
        // ifa/issues/123: resolve the slot in `cs->sym` -- the class whose
        // struct is actually stored into -- rather than reusing
        // `direct_slot`, which was found in the self FORMAL's class and
        // is equal only by luck. Under PYC_PREFIX_LAYOUT the two are
        // deliberately reordered and the luck runs out: the stale index
        // wrote a method pointer into a slot the struct declared
        // `_CG_string`, as a raw clang error.
        //
        // Falling back to `direct_slot` when the name is not found keeps
        // the behaviour the note above records -- recomputing
        // UNCONDITIONALLY (leaving slot = -1) regressed
        // poly_dispatch_low/high, where this lookup misses.
        //
        // ifa/187: and after clone() that struct is the CONCRETE type,
        // `cs->type`, not `cs->sym`. `cs->sym` can be the unspecialized
        // class, whose method members are never emitted and so are never
        // live: softrender's Vector4 CreationSets have `cs->sym` =
        // Vector4 (no live `add`) and `cs->type` = the clone that holds
        // `add` at e14, so they registered nothing, and their
        // constructors stored no `add`. The C backend hid it by also
        // storing the method into the prototype that every instance
        // copies; the LLVM backend installs slots only from this map, and
        // the dispatch called through NULL. The ancestry test above stays
        // on `cs->sym`: it is about the class, not its layout.
        Sym *ct = cs->type ? cs->type : cs->sym;
        int slot = cg_method_slot(ct, method_name);
        if (slot < 0 && !self_is_union) slot = direct_slot;
        if (slot < 0) {
          if (dbg_slot)
            fprintf(stderr, "[polyslot] %s: cs %s has NO LIVE SLOT for it\n", method_name,
                    cs->sym->name ? cs->sym->name : "?");
          continue;
        }
        int n_defs = 0, n_es_defs = 0, n_live = 0;
        for (AVar *def_av : cs->defs) {
          ++n_defs;
          if (!def_av || !def_av->contour_is_entry_set) continue;
          ++n_es_defs;
          EntrySet *creator_es = (EntrySet *)def_av->contour;
          Fun *fun_new = creator_es->fun;
          if (!fun_new || !fun_new->live) continue;
          ++n_live;
          Vec<PolymorphicSlot> *slots = cg_new_to_val_map.get(fun_new);
          if (!slots) {
            slots = new Vec<PolymorphicSlot>();
            cg_new_to_val_map.put(fun_new, slots);
          }
          // Find existing registration for this (slot, ct) — replace if less specific.
          // Keying on (slot, ct) prevents two unrelated classes constructed in the
          // same function (e.g. __main__) from colliding when they share a slot index.
          int existing = -1;
          for (int k = 0; k < slots->n; k++)
            if ((*slots)[k].slot == slot && (*slots)[k].classes && (*slots)[k].classes->set_in(ct)) {
              existing = k;
              break;
            }
          // ifa/206: whichever clone wins this (constructor, slot), it is
          // stored into objects of `ct`.
          if (existing >= 0) (*slots)[existing].classes->set_add(ct);
          if (existing >= 0) {
            if ((*slots)[existing].fun_val == fun_val) continue;  // exact dup
            // ifa/121: two clones compete for one object's slot; the loser
            // is never called through it. Sound only if they are
            // interchangeable (or one overrides the other).
            if (getenv("IFA_DBG_CLONEEQ")) {
              Fun *prev = (*slots)[existing].fun_val;
              bool same_decl = prev && prev->sym == fun_val->sym;
              if (getenv("IFA_DBG_CLONEEQ")[0] == '2' && same_decl && !clones_same_class(prev, fun_val)) {
                extern void clone_eq_dump(Fun *, Fun *);
                clone_eq_dump(prev, fun_val);
              }
              fprintf(stderr, "CLONEEQ slot-compete %s ctor=%s slot=%d %s\n", method_name,
                      fun_new->sym && fun_new->sym->name ? fun_new->sym->name : "?", slot,
                      !same_decl ? "different-method(override)" : clones_same_class(prev, fun_val) ? "interchangeable"
                                                                                                   : "NOT-INTERCHANGEABLE");
            }
            // An OVERRIDE beats what it overrides, whatever order the two
            // register in. Both candidates passed the ancestor filter above,
            // so each is declared on `cs->sym` or an ancestor of it; Python
            // resolves the slot to the MOST-DERIVED of those. Before this, a
            // tie on specificity kept whichever registered first -- measured
            // on pygmy: `everythingshader.shade` calls `shader.shade(self, ..)`,
            // so a `shader.shade` clone has self = everythingshader too, and
            // it took everythingshader's slot at HEAD for spotshader and,
            // after ifa/151 reordered the clones, for everythingshader --
            // rendering one class's objects with the base shader either way.
            // Structural: declared owners and `specializers`, never names.
            {
              Fun *prev = (*slots)[existing].fun_val;
              Sym *po = (prev && prev->sym && prev->sym->has.n > 1) ? prev->sym->has[1]->must_specialize : nullptr;
              Sym *no = (fun_val->sym->has.n > 1) ? fun_val->sym->has[1]->must_specialize : nullptr;
              if (po && no && po != no) {
                if (po->specializers.set_in(no)) {  // new owner is more derived
                  (*slots)[existing].fun_val = fun_val;
                  (*slots)[existing].specificity = specificity;
                  continue;
                }
                if (no->specializers.set_in(po)) continue;  // existing is more derived
              }
            }
            if (specificity < (*slots)[existing].specificity) {
              // More specific: replace existing registration.
              (*slots)[existing].fun_val = fun_val;
              (*slots)[existing].specificity = specificity;
            }
            // else: existing is equally or more specific, keep it
            continue;
          }
          PolymorphicSlot ps;
          ps.slot = slot;
          ps.fun_val = fun_val;
          ps.specificity = specificity;
          ps.classes = new Vec<Sym *>();
          ps.classes->set_add(ct);
          slots->add(ps);
        }
        if (dbg_slot)
          fprintf(stderr, "[polyslot] %s fun=%d selfunion=%d selftype=%s : cs %s slot %d defs=%d es_defs=%d live=%d\n",
                  method_name, fun_val->id, self_is_union ? 1 : 0,
                  (self_type && self_type->name) ? self_type->name : "-", cs->sym->name ? cs->sym->name : "?", slot,
                  n_defs, n_es_defs, n_live);
      }
    }
  }

}

// ifa/121: THE DISPATCH-ARM PLAN. A class-tag arm used to call through the
// receiver's method slot, and cg_build_new_to_val_map fills each
// (constructor, slot) with ONE clone. Where two clones of a method compete
// for that slot, the loser is never called -- even at a site whose FA edge
// chose it. So each arm is decided from what the SITE chose:
//
//   ARM_SLOT     every clone installed in that class's slot is
//                interchangeable with the site's clone, and one call can call
//                them all (same_slot_call): the slot call is right (and
//                ifa/186 can make the whole chain one call);
//   ARM_DIRECT   the site has one clone for the class and the slot may hold
//                another: call the site's clone directly after the tag test;
//   ARM_BY_TYPE  the site has several clones for the class, but one for each
//                of its concrete types: the family's types get their own tags
//                (cg_plan_concrete_tags), one arm for each clone (issues/277);
//   ARM_AMBIGUOUS one object reaches two non-interchangeable clones, which no
//                tag test separates.
//
// The objects reaching an arm are those whose tag is that class's
// (cg_tag_name, shared by all clones of a class), so the installed
// clones are read from every CreationSet whose concrete type carries it.
struct ArmPlanRec {
  int plan;
  Fun *fun;  // ARM_DIRECT: the clone the site chose for the class
  Vec<Sym *> types;      // ARM_BY_TYPE: the concrete types that reach the site,
  Vec<Fun *> type_funs;  // and the clone each takes
};
static Map<PNode *, Map<Sym *, ArmPlanRec *> *> dispatch_arm_plans;  // keyed by tag family
static int arm_plan_counts[4];

// The clones the constructors of `cs` install in its slot for `method_name`.
static void installed_slot_clones(CreationSet *cs, cchar *method_name, Vec<Fun *> &out) {
  Sym *ct = cs->type ? cs->type : cs->sym;
  int slot = cg_method_slot(ct, method_name);
  static int dbg3 = -1;
  if (dbg3 < 0) { cchar *e = getenv("IFA_DBG_DISPATCHARMS"); dbg3 = e && e[0] == '3'; }
  if (dbg3) {
    fprintf(stderr, "  inst cs=%d ct=%s#%d slot=%d defs=%d:", cs->id, ct->name ? ct->name : "?", ct->id, slot, cs->defs.n);
    for (AVar *d : cs->defs) if (d) {
      Fun *fn = d->contour_is_entry_set ? ((EntrySet *)d->contour)->fun : nullptr;
      Vec<PolymorphicSlot> *ps = fn ? cg_new_to_val_map.get(fn) : nullptr;
      fprintf(stderr, " [es=%d fun=%d live=%d map=%d", d->contour_is_entry_set, fn ? fn->id : -1, fn ? fn->live : -1, ps ? ps->n : -1);
      if (ps) for (PolymorphicSlot &q : *ps) fprintf(stderr, " s%d", q.slot);
      fprintf(stderr, "]");
    }
    fprintf(stderr, "\n");
  }
  if (slot < 0) return;
  for (AVar *def_av : cs->defs) {
    if (!def_av || !def_av->contour_is_entry_set) continue;
    Fun *fun_new = ((EntrySet *)def_av->contour)->fun;
    Vec<PolymorphicSlot> *slots = fun_new ? cg_new_to_val_map.get(fun_new) : nullptr;
    if (slots)
      for (PolymorphicSlot &ps : *slots)
        if (ps.slot == slot && ps.fun_val) out.set_add(ps.fun_val);
  }
}

static void poly_dispatch_members(Sym *t, Vec<Sym *> &out);

static bool all_interchangeable(Vec<Fun *> &v, Fun *with) {
  for (Fun *g : v)
    if (g && !clones_interchangeable(with, g)) return false;
  return true;
}

// Can one call through a method slot, typed for `a`, call `b` too? The slot's
// call has one function type, so both must take the same live formals and pass
// each, and the result, the same way: a number and a pointer use different
// registers, and {None, number} is two words. Any two pointers are alike.
static bool same_slot_call(Fun *a, Fun *b) {
  if (a == b) return true;
  auto same = [](Var *x, Var *y) {
    if (!x || !y) return x == y;
    bool vx = cg_repr(x).scalar() || cg_nil_scalar(x), vy = cg_repr(y).scalar() || cg_nil_scalar(y);
    return vx == vy && (!vx || !strcmp(c_type(x), c_type(y)));
  };
  if (a->sym->is_async != b->sym->is_async) return false;
  if (!a->sym->is_async && !same(a->rets.n ? a->rets[0] : nullptr, b->rets.n ? b->rets[0] : nullptr)) return false;
  for (Fun *f : {a, b})
    for (MPosition *p : f->positional_arg_positions) {
      Var *x = a->args.get(p), *y = b->args.get(p);
      if (x && !x->live) x = nullptr;
      if (y && !y->live) y = nullptr;
      if (!same(x, y)) return false;
    }
  return true;
}

void cg_build_dispatch_arm_plans(FA *fa) {
  dispatch_arm_plans.clear();
  for (int &c : arm_plan_counts) c = 0;
  const bool dbg = getenv("IFA_DBG_DISPATCHARMS") != nullptr;
  for (Fun *f : fa->funs) {
    if (!f || !f->live) continue;
    for (int ci = 0; ci < f->calls.n; ci++) {
      PNode *pn = f->calls[ci].key;
      Vec<Fun *> *fns = f->calls[ci].value;
      if (!pn || !fns || fns->n < 2) continue;
      Vec<cchar *> directly_owned;
      poly_dispatch_directly_owned(fns, directly_owned);
      // Per receiver CreationSet, the site's candidates for it -- read from
      // each candidate's EntrySets (its receiver formal's CreationSets), so a
      // class with two clones split by creation point is resolved per object.
      Map<CreationSet *, Vec<Fun *> *> by_cs;
      Map<Sym *, Vec<Sym *> *> types_of;  // tag family -> its concrete types
      Map<Sym *, int> recv_at;            // tag family -> the receiver's rval, plus one
      Vec<Sym *> names;
      for (Fun *c : *fns) {
        if (!c || !c->sym || !c->sym->name) continue;
        Vec<Sym *> rts;
        Vec<int> sl, ri;
        poly_dispatch_classtag_targets(c, pn, directly_owned, rts, sl, ri);
        for (int k = 0; k < rts.n; k++) {
          Sym *rt = rts[k];
          if (!rt || !rt->name || rt->is_system_type || !cg_has_classtag(rt)) continue;
          Sym *fam = cg_tag_family(rt);
          Vec<Sym *> *ts = types_of.get(fam);
          if (!ts) { ts = new Vec<Sym *>; types_of.put(fam, ts); names.add(fam); }
          ts->set_add(rt);
          recv_at.put(fam, ri[k] + 1);
          MPosition mp;
          mp.push(ri[k] + 1);
          MPosition *cp = cannonicalize_mposition(mp);
          auto note = [&](AVar *a) {
            if (!a || !a->out) return;
            for (CreationSet *cs : a->out->sorted) {
              if (!cs || (cs->type ? cs->type : cs->sym) != rt) continue;
              Vec<Fun *> *v = by_cs.get(cs);
              if (!v) { v = new Vec<Fun *>; by_cs.put(cs, v); }
              v->set_add(c);
            }
          };
          // What THIS site passes: the candidate's in-edges from this
          // caller's contours at this call (codegen's PNode is the clone's
          // copy; it shares the original's `code`), filtered per edge. An
          // EntrySet's own receiver set is the union over all its callers,
          // so it is only the fallback when no edge is matched.
          bool matched = false;
          for (EntrySet *es : c->ess) {
            if (!es) continue;
            for (AEdge *e : es->edges) {
              if (!e || !e->from || !e->pnode || e->pnode->code != pn->code || !f->ess.in(e->from)) continue;
              AVar *a = e->filtered_args.get(cp);
              if (!a) a = e->args.get(cp);
              if (a) { matched = true; note(a); }
            }
          }
          if (!matched)
            for (EntrySet *es : c->ess)
              if (es) note(es->args.get(cp));
        }
      }
      if (!names.n) continue;
      Map<Sym *, ArmPlanRec *> *plans = new Map<Sym *, ArmPlanRec *>;
      for (Sym *fam : names) {
        cchar *nm = fam->name ? fam->name : "?";
        Vec<Sym *> *ts = types_of.get(fam);
        ts->set_to_vec();
        bool cs_ambiguous = false, one_for_tag = true, slot_ok = true;
        Fun *tag_fun = nullptr;
        int reached = 0;
        ArmPlanRec *rec = new ArmPlanRec;
        bool type_decides = true;
        for (Sym *t : *ts) {
          if (!t) continue;
          Fun *type_fun = nullptr;
          for (CreationSet *cs : t->creators) {
            if (!cs) continue;
            Vec<Fun *> *cands = by_cs.get(cs);
            if (!cands || !cands->n) continue;  // never reaches this site
            reached++;
            cands->set_to_vec();
            // One object, two non-interchangeable clones: chosen by something
            // other than the receiver, which neither a tag nor a slot carries.
            if (!all_interchangeable(*cands, cands->v[0])) {
              cs_ambiguous = true;
              if (dbg && getenv("IFA_DBG_DISPATCHARMS")[0] == '2') {
                fprintf(stderr, "  ambiguous cs=%d ct=%d defs=%d:", cs->id, t->id, cs->defs.n);
                for (Fun *g : *cands) fprintf(stderr, " fun%d", g->id);
                fprintf(stderr, "\n");
              }
            }
            if (!tag_fun) tag_fun = cands->v[0];
            else if (!clones_interchangeable(tag_fun, cands->v[0])) one_for_tag = false;
            if (!same_slot_call(tag_fun, cands->v[0])) slot_ok = false;
            if (!type_fun) type_fun = cands->v[0];
            else if (!clones_interchangeable(type_fun, cands->v[0])) type_decides = false;
            Vec<Fun *> inst;
            installed_slot_clones(cs, cands->v[0]->sym->name, inst);
            if (!inst.n || !all_interchangeable(inst, cands->v[0])) {
              slot_ok = false;
              if (dbg && getenv("IFA_DBG_DISPATCHARMS")[0] == '2')
                fprintf(stderr, "  why %s.%s cs=%d: %s (installed %d)\n", nm, cands->v[0]->sym->name, cs->id,
                        !inst.n ? "nothing installed" : "installed clone differs", inst.n);
            }
          }
          if (type_fun) {
            rec->types.add(t);
            rec->type_funs.add(type_fun);
          }
        }
        // Every type of the family that the receiver may be needs its arm.
        if (int r = recv_at.get(fam); r > 0 && r <= pn->rvals.n && pn->rvals[r - 1]) {
          Vec<Sym *> ms;
          poly_dispatch_members(pn->rvals[r - 1]->type, ms);
          for (Sym *m : ms)
            if (m && cg_has_classtag(m) && cg_tag_family(m) == fam && !rec->types.in(m)) type_decides = false;
        }
        // No receiver CreationSet traced to this tag (a candidate reached by
        // a union formal the walk above does not see): the slot is unproven,
        // and the emitter's own candidate is the one to call.
        if (!reached) slot_ok = false;
        int plan = cs_ambiguous  ? ARM_AMBIGUOUS
                   : slot_ok     ? ARM_SLOT
                   : one_for_tag ? ARM_DIRECT
                   : type_decides && rec->types.n > 1 ? ARM_BY_TYPE
                                                        : ARM_AMBIGUOUS;
        rec->plan = plan;
        rec->fun = tag_fun;
        plans->put(fam, rec);
        arm_plan_counts[plan]++;
        if (dbg && plan != ARM_SLOT)
          fprintf(stderr, "DISPATCHARM %s %s:%d %s.%s types=%d reached=%d%s\n", plan == ARM_DIRECT ? "direct" : plan == ARM_BY_TYPE ? "by-type" : "AMBIGUOUS",
                  pn->code ? pn->code->pathname() : "?", pn->code ? pn->code->line() : 0, nm,
                  tag_fun && tag_fun->sym->name ? tag_fun->sym->name : "?", ts->n, reached,
                  cs_ambiguous ? " (one object, two clones)" : "");
      }
      dispatch_arm_plans.put(pn, plans);
    }
  }
  if (dbg)
    fprintf(stderr, "DISPATCHARM arms slot=%d direct=%d ambiguous=%d by-type=%d\n", arm_plan_counts[0],
            arm_plan_counts[1], arm_plan_counts[2], arm_plan_counts[3]);
}

static ArmPlanRec *dispatch_arm_rec(PNode *pn, Sym *cls) {
  Map<Sym *, ArmPlanRec *> *plans = pn ? dispatch_arm_plans.get(pn) : nullptr;
  if (!plans || !cls) return nullptr;
  return plans->get(cg_tag_family(cls));
}

int dispatch_arm_plan(PNode *pn, Sym *cls) {
  ArmPlanRec *r = dispatch_arm_rec(pn, cls);
  return r ? r->plan : ARM_SLOT;
}

// See codegen_common.h.
void dispatch_arm_tag_members(PNode *pn, Sym *cls, Vec<Sym *> &out) {
  ArmPlanRec *r = dispatch_arm_rec(pn, cls);
  int at = r && r->plan == ARM_BY_TYPE ? r->types.index(cls) : -1;
  if (at < 0) {
    cg_tag_family_members(cls, out);
    return;
  }
  for (int i = 0; i < r->types.n; i++)
    if (clones_interchangeable(r->type_funs[at], r->type_funs[i])) out.add(r->types[i]);
}

// See codegen_common.h.
void apply_dispatch_arm_plans(PNode *pn, Vec<Fun *> *fns, Vec<Sym *> &classes, Vec<int> &slots, Vec<Fun *> &class_funs) {
  static int on = -1;
  if (on < 0) { cchar *e = getenv("PYC_DISPATCH_ARM_PLANS"); on = e ? atoi(e) : 1; }  // 0: the old slot-only arms, for A/B
  if (!on) return;
  const int n = classes.n;
  for (int ci = 0; ci < n; ci++) {
    if (slots[ci] == -1) continue;  // already a direct call (a closure carrier)
    ArmPlanRec *r = dispatch_arm_rec(pn, classes[ci]);
    if (!r || r->plan == ARM_SLOT) continue;
    if (r->plan == ARM_BY_TYPE) {
      // One arm for each distinct clone, testing the types that take it
      // (dispatch_arm_tag_members). The first replaces this one.
      Vec<Fun *> done;
      for (int i = 0; i < r->types.n; i++) {
        bool seen = false;
        for (Fun *d : done) if (clones_interchangeable(d, r->type_funs[i])) seen = true;
        if (seen) continue;
        if (!done.n) {
          classes[ci] = r->types[i];
          slots[ci] = -1;
          class_funs[ci] = r->type_funs[i];
        } else {
          classes.add(r->types[i]);
          slots.add(-1);
          class_funs.add(r->type_funs[i]);
        }
        done.add(r->type_funs[i]);
      }
      continue;
    }
    if (r->plan == ARM_AMBIGUOUS) {
      // One receiver object reaches two clones that differ in behaviour,
      // chosen by a non-receiver argument (softrender's Vector4.add over
      // int- and float-field Vector4s). Both share one class tag, so no
      // test separates them, and the slot holds the one its constructor
      // installed. Calling it is the old behaviour, sound only if the
      // argument's concrete type is that clone's at run time: an
      // accommodation, so permissive mode keeps it and says so, and
      // --strict refuses (issues/171).
      if (!fruntime_errors)
        codegen_unresolved_send(pn, fns,
                                "one receiver object reaches two clones that are not interchangeable, chosen by an "
                                "argument that neither its class tag nor its method slot carries (ifa/121)");
      static Vec<PNode *> warned;
      if (warned.set_add(pn))
        fprintf(stderr,
                "%s:%d: warning: the call to '%s' reaches two versions of it for one receiver object, chosen by an "
                "argument's type; the object's method slot decides, which is right only if that argument has the type "
                "its version expects. Permissive, refused under --strict (ifa/121)\n",
                pn->code ? pn->code->pathname() : "?", pn->code ? pn->code->line() : 0,
                r->fun && r->fun->sym && r->fun->sym->name ? r->fun->sym->name : "?");
      continue;
    }
    if (r->fun) {
      slots[ci] = -1;
      class_funs[ci] = r->fun;
    }
  }
}

Sym *closure_fun_type(Var *v) {
  Sym *t = v->type;
  if (!t) return nullptr;
  // Nullable closure: SUM{nil_type, closure}. pass2 already
  // types this SUM as the closure struct pointer in C, so the
  // unpacking path can treat it as the closure component.
  if (t->type_kind == Type_SUM && t->has.n == 2) {
    if (t->has[0] == sym_nil_type)
      t = t->has[1];
    else if (t->has[1] == sym_nil_type)
      t = t->has[0];
  }
  if (t->type_kind == Type_FUN && !t->fun && t->has.n) return t;
  return nullptr;
}

int is_closure_var(Var *v) { return closure_fun_type(v) != nullptr; }

Sym *closure_const_slot(Var *v, Var *index) {
  if (!index || !index->sym || !index->sym->constant) return nullptr;
  int i = atoi(index->sym->constant);
  if (Sym *ct = closure_fun_type(v)) return i >= 0 && i < ct->has.n ? ct : nullptr;
  // One of several closures (issues/255): any one's layout reads the slot when
  // it and what is before it are pointers in each.
  Sym *t = v->type, *first = nullptr;
  if (i < 0 || !t || t->type_kind != Type_SUM) return nullptr;
  for (Sym *m : t->has) {
    if (m == sym_nil_type) continue;
    if (!m || m->type_kind != Type_FUN || m->fun || i >= m->has.n) return nullptr;
    for (int k = 0; k <= i; k++)
      if (!m->has[k] || !m->has[k]->type || (!m->has[k]->type->is_symbol && cg_repr(m->has[k]->type).scalar())) return nullptr;
    if (!first) first = m;
  }
  return first;
}

// issues/112: two clones of one source function can reach a call site
// with IDENTICAL C signatures -- same Sym, and every argument the same
// `type` POINTER, element type included. They differ only in FA contour
// identity, which C has no way to discriminate and no reason to: either
// one is a correct callee for these argument types. Measured on a
// copy-of-copy of a tuple, where `self[k]` inside tuple.__deepcopy__
// drew two clones of tuple::__getitem__ whose receivers were both
// `tuple` with element `T` at the same addresses.
//
// The test is on the EMITTED C SIGNATURE, not on `type` pointers.
// 983ac5a4 widened it and this comment kept describing the old rule, so
// state what it actually does now:
//
//   - same Sym and same arity, as before;
//   - a parameter or return whose `type` POINTER differs still matches
//     when `c_type()` gives the same string, because two Syms that print
//     as one C type ARE one C type to the caller -- that is the whole
//     question being asked here;
//   - a DEAD parameter is skipped, and both sides must agree on which
//     ones are dead. `write_c_fun_proto` (cg.cc) emits no parameter for
//     a `!live` formal, so a dead argument is not part of the signature
//     it would be compared against.
//
// What it therefore does NOT establish is that the two funs BEHAVE the
// same -- only that C cannot tell their signatures apart, so a caller
// can be emitted against either. That is the right question for
// `get_target_fun_core` and for cg.cc's untagged-direct route, which use
// it to collapse indistinguishable clones of ONE source function;
// it would be the wrong question for anything choosing between different
// functions. Candidates that differ anywhere are still a genuine
// polymorphic call and still fall through to the dispatch machinery
// (and, failing that, the "matching function not found" assert).
bool identical_c_signature(Fun *a, Fun *b) {
  if (!a || !b) return false;
  if (a->sym != b->sym) {
    if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT: sym mismatch %s vs %s\n", a->sym->name, b->sym->name);
    return false;
  }
  if (a->args.n != b->args.n) {
    if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: args.n %d vs %d\n", a->sym->name, a->args.n, b->args.n);
    return false;
  }
  if (a->sym->ret != b->sym->ret) {
    if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: sym->ret mismatch\n", a->sym->name);
    return false;
  }
  if (a->rets.n != b->rets.n) {
    if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: rets.n %d vs %d\n", a->sym->name, a->rets.n, b->rets.n);
    return false;
  }
  for (int i = 0; i < a->rets.n; i++) {
    Sym *ta = a->rets[i] ? a->rets[i]->type : nullptr;
    Sym *tb = b->rets[i] ? b->rets[i]->type : nullptr;
    if (ta != tb) {
      cchar *ca = a->rets[i] ? c_type(a->rets[i]) : "_CG_void";
      cchar *cb = b->rets[i] ? c_type(b->rets[i]) : "_CG_void";
      if (strcmp(ca, cb) != 0) {
        if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: ret[%d] type %s vs %s\n", a->sym->name, i, ca, cb);
        return false;
      }
    }
  }
  for (int i = 0; i < a->args.n; i++) {
    if (!a->args[i].key) continue;
    Var *va = a->args[i].value;
    Var *vb = b->args.get(a->args[i].key);
    if (!va || !vb) {
      if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: arg[%d] null va=%p vb=%p\n", a->sym->name, i, va, vb);
      return false;
    }
    if (va->live != vb->live) {
      if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: arg[%d] live %d vs %d\n", a->sym->name, i, va->live, vb->live);
      return false;
    }
    if (!va->live) continue;
    if (va->type != vb->type) {
      cchar *ca = c_type(va);
      cchar *cb = c_type(vb);
      if (strcmp(ca, cb) != 0) {
        if (getenv("PYC_DBG_DISPATCH")) fprintf(stderr, "IDENT %s: arg[%d] type %s vs %s\n", a->sym->name, i, ca, cb);
        return false;
      }
    }
  }
  return true;
}

// ifa/129: how many call sites resolve to ONE target (a direct call) and
// how many stay polymorphic (a call through a method-pointer slot).
//
// The `splitter_*.py` tests used to assert which splitter STAGES fired.
// That pins the ROUTE the analysis took, not the property that matters, so
// it breaks under any architecture change even when the emitted code is
// identical or better -- measured under PYC_CSDCPA1, which changes all four
// stage lists while three of the four emit the same calls. This is the
// property itself: "we should get direct calls if at all possible."
//
// Counted HERE, from `get_target_fun_core`, and not in either emitter,
// because the two backends decide with different predicates -- cg.cc asks
// `get_target_fun`, cg_emit_llvm.cc asks `callees->n > 1` -- and a test
// golden is shared by both. The resolver is what both consult, and
// resolvability is a fact about the analysis result rather than about who
// prints it.
static Sym *method_receiver_type(Fun *cand, PNode *pn);
void report_call_resolution(FA *fa) {
  if (!getenv("PYC_DBG_CALLS")) return;
  long direct = 0, dynamic = 0, niltest = 0;
  for (Fun *f : fa->pdb->funs) {
    if (!f->live) continue;
    Vec<PNode *> nodes;
    f->collect_PNodes(nodes);
    for (PNode *n : nodes) {
      if (n->code->kind != Code_SEND) continue;
      Vec<Fun *> *fns = f->calls.get(n);
      if (!fns || !fns->n) continue;  // no candidates: a primitive, not a call
      if (Fun *t = get_target_fun_core(n, f)) {
        ++direct;
        // PYC_DBG_CALLS=2 names each direct call, to attribute a count change.
        if (atoi(getenv("PYC_DBG_CALLS")) >= 2)
          fprintf(stderr, "CALL %s -> %s\n", f->sym->name ? f->sym->name : "?", t->sym->name ? t->sym->name : "?");
      } else if (nil_tested_target(n, f, nullptr)) {
        ++niltest;
        if (atoi(getenv("PYC_DBG_CALLS")) >= 2)
          fprintf(stderr, "NILTEST %s:%d in %s\n", n->code->pathname(), n->code->line(), f->sym->name ? f->sym->name : "?");
      } else {
        ++dynamic;
        // PYC_DBG_CALLS=3 names each dynamic call and its candidates.
        if (atoi(getenv("PYC_DBG_CALLS")) >= 3) {
          fprintf(stderr, "DYNCALL %s:%d in %s ->", n->code->pathname(), n->code->line(),
                  f->sym->name ? f->sym->name : "?");
          for (Fun *c : *fns)
            if (Sym *rt = method_receiver_type(c, n))
              fprintf(stderr, " %s#%d(%s:%d)[%s]", c->sym->name ? c->sym->name : "?", c->id, c->sym->pathname(),
                      c->sym->line(), rt->name ? rt->name : (rt->type_kind == Type_SUM ? "union" : "?"));
            else
              fprintf(stderr, " %s#%d(%s:%d)", c->sym->name ? c->sym->name : "?", c->id, c->sym->pathname(), c->sym->line());
          // The receivers' common user-defined ancestor, if any:
          // shared-ancestor polymorphism is hoisted, an unrelated union is
          // a precision failure (AGENTS.md).
          Vec<Sym *> recvs;
          for (Fun *c : *fns)
            if (Sym *rt = method_receiver_type(c, n)) {
              if (rt->type_kind == Type_SUM) {
                for (Sym *m : rt->has) if (m) recvs.set_add(m);
              } else
                recvs.set_add(rt);
            }
          Vec<Sym *> common;
          bool first = true;
          for (Sym *r : recvs) {
            if (!r || r == sym_nil_type) continue;
            // A clone's `specializes` names the ORIGINAL parents; compare
            // originals, which a clone's creators carry.
            if (r->creators.n && r->creators[0] && r->creators[0]->sym) r = r->creators[0]->sym;
            Vec<Sym *> anc, work;
            anc.set_add(r);
            work.add(r);
            for (int i = 0; i < work.n; i++)
              for (Sym *p : work[i]->specializes)
                if (p && anc.set_add(p)) work.add(p);
            if (first) {
              for (Sym *a : anc) if (a) common.set_add(a);
              first = false;
            } else {
              Vec<Sym *> keep;
              for (Sym *a : common) if (a && anc.set_in(a)) keep.set_add(a);
              common.move(keep);
            }
          }
          fprintf(stderr, " ancestors:");
          for (Sym *a : common)
            if (a && !a->is_builtin && !a->is_system_type) fprintf(stderr, " %s", a->name ? a->name : "?");
          fprintf(stderr, "\n");
        }
      }
    }
  }
  // A nullable receiver decided by a null test (nil_tested_target) is not a
  // dispatch; it is reported apart, and only when there is one, so a program
  // without one keeps its line.
  if (niltest)
    fprintf(stderr, "CALLS: direct=%ld dynamic=%ld niltest=%ld\n", direct, dynamic, niltest);
  else
    fprintf(stderr, "CALLS: direct=%ld dynamic=%ld\n", direct, dynamic);
}

// ifa/132: identical C signatures do not make two clones interchangeable
// when their RECORD arguments' members hold different contents. Two
// CreationSets of one class can share a struct (each member has the same
// C type) while a member holds an int-list in one and a float-list in the
// other -- `_CG_list` does not say which -- so each clone's body reads its
// own receiver's elements differently. quameon: after the per-receiver
// split of `coulomb_pot.compute_en_value`, the collapse called one clone
// for both receivers and read the int-list `charges` as float64.
// Refusing the collapse sends the call through the record's own method
// slot, which each instance stores per creation point. Only RECORD
// arguments are compared: those carry a tag and a slot to dispatch on.
static void record_member_contents(Fun *f, MPosition *p, Map<cchar *, Vec<CreationSet *> *> &out) {
  for (EntrySet *es : f->ess) {
    if (!es) continue;
    AVar *av = es->args.get(p);
    if (!av || !av->out || !av->out->type) continue;
    for (CreationSet *cs : av->out->type->sorted) {
      if (!cs || !cs->sym || cs->sym->type_kind != Type_RECORD) continue;
      for (AVar *iv : cs->vars) {
        if (!iv || !iv->var || !iv->var->sym || !iv->var->sym->name || !iv->out || !iv->out->type) continue;
        Vec<CreationSet *> *v = out.get(iv->var->sym->name);
        if (!v) out.put(iv->var->sym->name, (v = new Vec<CreationSet *>));
        for (CreationSet *c : iv->out->type->sorted) if (c) v->set_add(c);
      }
    }
  }
}

static bool clones_see_same_record_contents(Fun *a, Fun *b) {
  for (MPosition *p : a->positional_arg_positions) {
    Map<cchar *, Vec<CreationSet *> *> ma, mb;
    record_member_contents(a, p, ma);
    record_member_contents(b, p, mb);
    for (int i = 0; i < ma.n; i++) {
      if (!ma.v[i].key) continue;
      Vec<CreationSet *> *va = ma.v[i].value, *vb = mb.get(ma.v[i].key);
      if (!vb) continue;  // a member only one side reads is not a disagreement
      if (va->set_count() != vb->set_count()) return false;
      for (CreationSet *c : *va) if (c && !vb->set_in(c)) return false;
    }
  }
  return true;
}

// The type of a method candidate's RECEIVER formal: on a method send, the
// first formal after the selector.
static Sym *method_receiver_type(Fun *cand, PNode *pn) {
  if (!cand || !cand->sym || !pn || !pn->rvals.n || !pn->rvals[0] || !pn->rvals[0]->sym ||
      !pn->rvals[0]->sym->is_symbol)
    return nullptr;
  MPosition p;
  p.push(1);
  for (int pi = 0; pi < cand->sym->has.n + 2; pi++) {
    MPosition *cp = cannonicalize_mposition(p);
    p.inc();
    Var *av = cand->args.get(cp);
    if (!av || !av->type) continue;
    if (av->type == sym_symbol) continue;
    return av->type;
  }
  return nullptr;
}

// A method send on a NULLABLE receiver -- pointer types sharing one method, or
// None -- is not a
// dispatch: the null test decides it, and each arm calls one known function.
// Returns the non-None target (and the None class's method in `*nil_fn`) when
// the candidates are exactly that pair. Shared by the C emitter and the call
// census so the two agree.
Fun *nil_tested_target(PNode *n, Fun *f, Fun **nil_fn) {
  Vec<Fun *> *fns = f ? f->calls.get(n) : nullptr;
  if (!fns || fns->n != 2) return nullptr;
  Fun *nil = nullptr, *other = nullptr;
  for (Fun *c : *fns) {
    Sym *rt = method_receiver_type(c, n);
    if (!rt) return nullptr;
    if (rt == sym_nil_type) {
      if (nil) return nullptr;
      nil = c;
    } else {
      // A union receiver is several types sharing ONE method, which is what
      // a single candidate with a union `self` already is. Every member must
      // be a pointer, so that NULL means None and nothing else: a scalar
      // shares 0 with None. And the members must be all tagged (the emitter's
      // classtag arms, all calling this one candidate) or all untagged (its
      // untagged-direct arm), not a mix.
      if (other) return nullptr;
      int tagged = 0, untagged = 0;
      auto member = [&](Sym *m) {
        if (!m || m == sym_nil_type || m->num_kind) return false;
        if (cg_has_classtag(m)) ++tagged;
        else ++untagged;
        return true;
      };
      if (rt->type_kind == Type_SUM) {
        for (Sym *m : rt->has)
          if (!member(m)) return nullptr;
      } else if (!member(rt))
        return nullptr;
      if (tagged && untagged) return nullptr;
      other = c;
    }
  }
  if (!nil || !other) return nullptr;
  if (nil_fn) *nil_fn = nil;
  return other;
}

// ifa/121: CLONE EQUIVALENCE, before codegen. Two clones of one source
// function are INTERCHANGEABLE when their bodies are the same program:
// the same nodes in the same order, the same primitives, variables of the
// same types (numbered locally, in walk order), the same constants and
// globals, and calls to interchangeable targets. That last clause is
// recursive, so it is a partition refinement: start from the body with
// callees left out, then split classes by their callees' classes until
// nothing moves. Types are compared as Syms (union Syms are interned,
// ifa/120); a C type string is not needed.
//
// IFA_DBG_CLONEEQ=1 reports the partition, and get_target_fun_core reports
// each call site it collapses onto one clone whose candidates are NOT all
// in one class -- the narrowing ifa/121 says assumes an equivalence it
// never checks.
static Map<Fun *, int> clone_class_map;
static int clone_classes_ready = 0;
static std::string clone_body_key(Fun *f, bool with_callees) {
  std::string k;
  Map<Var *, int> vnum;
  int nvars = 0;  // not vnum.n, which is its table's size (issues/276)
  auto var = [&](Var *v) {
    if (!v) { k += "_;"; return; }
    int id = vnum.get(v);
    if (!id) vnum.put(v, (id = ++nvars));
    k += "v" + std::to_string(id) + ":" + std::to_string(v->type ? v->type->id : 0) + (v->live ? "L" : "d");
    Sym *c = v->constant ? v->constant : (v->sym && v->sym->is_constant ? v->sym : nullptr);
    if (c) k += std::string("=") + (c->constant ? c->constant : "?") + "#" + std::to_string(c->type ? c->type->id : 0);
    else if (v->sym && !v->sym->is_local) k += "g" + std::to_string(v->sym->id);
    k += ";";
  };
  for (int i = 0; i < f->args.n; i++)
    if (f->args[i].key) { k += "a" + std::to_string(Position2int(f->args[i].key->pos[0])); var(f->args[i].value); }
  for (Var *r : f->rets) { k += "r"; var(r); }
  Map<PNode *, int> pnum;
  Vec<PNode *> order;
  if (f->entry) { pnum.put(f->entry, 1); order.add(f->entry); }
  for (int i = 0; i < order.n; i++)
    for (PNode *q : order[i]->cfg_succ)
      if (q && !pnum.get(q)) { pnum.put(q, order.n + 1); order.add(q); }
  for (PNode *n : order) {
    k += "|" + std::to_string(n->code ? (int)n->code->kind : -1) + "p" + std::to_string(n->prim ? n->prim->index : -1) +
         (n->live ? "L" : "d") + (n->fa_live ? "F" : "f") + ":";
    for (Var *v : n->lvals) var(v);
    k += "<";
    for (Var *v : n->rvals) var(v);
    for (PNode *m : n->phi) { k += "phi"; for (Var *v : m->lvals) var(v); for (Var *v : m->rvals) var(v); }
    for (PNode *m : n->phy) { k += "phy"; for (Var *v : m->lvals) var(v); for (Var *v : m->rvals) var(v); }
    k += ">";
    for (PNode *q : n->cfg_succ) k += std::to_string(q ? pnum.get(q) : 0) + ",";
    if (with_callees)
      if (Vec<Fun *> *fs = f->calls.get(n)) {
        Vec<int> cls;
        for (Fun *t : *fs) cls.set_add(t ? clone_class_map.get(t) : 0);
        cls.set_to_vec();
        if (cls.n > 1) qsort(cls.v, cls.n, sizeof(int), [](const void *a, const void *b) { return *(const int *)a - *(const int *)b; });
        k += "c";
        for (int c : cls) k += std::to_string(c) + ",";
      }
  }
  return std::to_string(f->sym ? f->sym->id : 0) + "#" + k;
}

void compute_clone_equivalence(FA *fa) {
  struct timespec t0, t1;
  clock_gettime(CLOCK_MONOTONIC, &t0);
  clone_class_map.clear();
  Vec<Fun *> funs;
  for (Fun *f : fa->funs) if (f && f->live) funs.add(f);
  std::map<std::string, int> ids;
  for (Fun *f : funs) {
    std::string key = clone_body_key(f, false);
    auto it = ids.find(key);
    int c = it != ids.end() ? it->second : (ids[key] = (int)ids.size() + 1);
    clone_class_map.put(f, c);
  }
  int nclasses = (int)ids.size(), rounds = 0;
  for (;;) {
    rounds++;
    std::map<std::string, int> next;
    Map<Fun *, int> nm;
    for (Fun *f : funs) {
      std::string key = std::to_string(clone_class_map.get(f)) + "@" + clone_body_key(f, true);
      auto it = next.find(key);
      int c = it != next.end() ? it->second : (next[key] = (int)next.size() + 1);
      nm.put(f, c);
    }
    for (Fun *f : funs) clone_class_map.put(f, nm.get(f));
    if ((int)next.size() == nclasses) break;
    nclasses = (int)next.size();
  }
  clone_classes_ready = 1;
  if (getenv("IFA_DBG_CLONEEQ")) {
    std::map<int, int> sz;
    for (Fun *f : funs) sz[clone_class_map.get(f)]++;
    int dup = 0;
    for (auto &kv : sz) dup += kv.second - 1;
    clock_gettime(CLOCK_MONOTONIC, &t1);
    fprintf(stderr, "CLONEEQ live_funs=%d classes=%d interchangeable_duplicates=%d rounds=%d ms=%.1f\n", funs.n, nclasses,
            dup, rounds, (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
  }
}

void clone_eq_dump(Fun *a, Fun *b) {
  std::string ka = clone_body_key(a, false), kb = clone_body_key(b, false);
  // first differing token, and the arg/ret types of both
  size_t i = 0;
  while (i < ka.size() && i < kb.size() && ka[i] == kb[i]) i++;
  size_t st = i > 120 ? i - 120 : 0;
  fprintf(stderr, "CLONEEQ-diff fun %d vs %d (len %zu vs %zu) at %zu:\n  A ...%s\n  B ...%s\n", a->id, b->id, ka.size(),
          kb.size(), i, ka.substr(st, 260).c_str(), kb.substr(st, 260).c_str());
  for (Fun *f : {a, b}) {
    fprintf(stderr, "  fun %d args:", f->id);
    for (int j = 0; j < f->args.n; j++)
      if (f->args[j].key && f->args[j].value)
        fprintf(stderr, " %s:%s%s", f->args[j].value->sym && f->args[j].value->sym->name ? f->args[j].value->sym->name : "_",
                f->args[j].value->type && f->args[j].value->type->name ? f->args[j].value->type->name : "?",
                f->args[j].value->live ? "" : "(dead)");
    fprintf(stderr, "\n");
  }
}

static bool clones_same_class(Fun *a, Fun *b) {
  if (!clone_classes_ready) return false;
  int c = clone_class_map.get(a);
  return c && c == clone_class_map.get(b);
}

// See codegen_common.h.
bool clones_interchangeable(Fun *a, Fun *b) {
  if (a == b) return true;
  if (!clone_classes_ready) return true;  // a caller that never computed them (the V frontend): no claim
  bool same = clones_same_class(a, b);
  if (!same && getenv("IFA_DBG_CLONEEQ"))
    fprintf(stderr, "CLONEEQ refuse-collapse %s: fun %d vs %d are not interchangeable\n",
            a->sym && a->sym->name ? a->sym->name : "?", a->id, b->id);
  return same;
}

static bool candidates_interchangeable(Vec<Fun *> *fns) {
  if (!clone_classes_ready) return true;  // not computed: no claim
  int c = clone_class_map.get(fns->v[0]);
  for (int i = 1; i < fns->n; i++)
    if (!c || clone_class_map.get(fns->v[i]) != c) return false;
  return true;
}

Fun *get_target_fun_core(PNode *n, Fun *f) {
  Vec<Fun *> *fns = f->calls.get(n);
  if (!fns || !fns->n) return nullptr;
  if (fns->n == 1) return fns->v[0];
  // ifa/121: agreeing on the C signature lets a caller be EMITTED against
  // either clone; it does not make them the same function. Collapsing
  // onto fns->v[0] also needs them interchangeable (compute_clone_equivalence).
  for (int i = 1; i < fns->n; i++)
    if (!identical_c_signature(fns->v[0], fns->v[i]) || !clones_see_same_record_contents(fns->v[0], fns->v[i]) ||
        !clones_interchangeable(fns->v[0], fns->v[i]))
      return nullptr;
  if (getenv("PYC_DBG_DISPATCH"))
    fprintf(stderr, "[dispatch] %d indistinguishable clones of %s collapsed\n", fns->n,
            fns->v[0]->sym->name ? fns->v[0]->sym->name : "?");
  if (getenv("IFA_DBG_CLONEEQ")) {
    static Vec<PNode *> reported;
    if (reported.set_add(n))
      fprintf(stderr, "CLONEEQ collapse%s %s:%d %s candidates=%d\n", candidates_interchangeable(fns) ? "" : "-not-equivalent",
              n->code ? n->code->pathname() : "?", n->code ? n->code->line() : 0,
              fns->v[0]->sym->name ? fns->v[0]->sym->name : "?", fns->n);
  }
  return fns->v[0];
}

// -------------------------------------------------------------
// Polymorphic call-site classtag/nil-receiver resolution -- see
// codegen_common.h's declarations for the full rationale.
// -------------------------------------------------------------

void poly_dispatch_directly_owned(Vec<Fun *> *candidates, Vec<cchar *> &out) {
  if (!candidates) return;
  for (int fi = 0; fi < candidates->n; fi++) {
    Fun *fv = (*candidates)[fi];
    if (!fv || !fv->sym || !fv->sym->name) continue;
    cchar *mname = fv->sym->name;
    MPosition dap;
    dap.push(1);
    for (int pi = 0; pi < fv->sym->has.n + 2; pi++) {
      MPosition *cp = cannonicalize_mposition(dap);
      dap.inc();
      Var *argv = fv->args.get(cp);
      if (!argv || !argv->type) continue;
      Sym *csym = argv->type;
      if (csym->type_kind == Type_SUM) continue;  // ambiguous -- not direct ownership
      for (int k = 0; k < csym->has.n; k++) {
        if (csym->has[k] && csym->has[k]->name == mname && cg_field_live(csym, k)) {
          out.set_add(csym->name);
          break;
        }
      }
      break;
    }
  }
}

// Does the attribute `name` of record type `t` hold `candidate`'s function (or
// the instance carrying its captured variables)? Two classes' values can be
// analysed as each other's when the functions do not say which class `self` is.
static bool cg_class_value_holds(Sym *t, cchar *name, Fun *candidate) {
  MPosition p;
  p.push(1);
  MPosition *cp = cannonicalize_mposition(p);
  Vec<CreationSet *> fns;
  for (EntrySet *es : candidate->ess)
    if (AVar *a = es ? es->args.get(cp) : nullptr)
      for (CreationSet *c : a->out->sorted) fns.set_add(c);
  if (!fns.n) return true;
  bool known = false;
  for (CreationSet *cs : t->creators) {
    AVar *iv = cs ? cs->var_map.get(if1_cannonicalize_string(if1, name)) : nullptr;
    if (!iv || !iv->out->n) continue;
    known = true;
    for (CreationSet *c : iv->out->sorted) if (fns.set_in(c)) return true;
  }
  return !known;
}

// pyc issues/251: on a method send whose arm for class `cls` calls `candidate`
// directly, the first argument is the selector; a function with captured
// variables wants the instance that carries them, which the receiver holds as
// the attribute's value. Returns that field, or -1 when `candidate` reads no
// such argument.
int cg_class_value_carrier_slot(Fun *candidate, PNode *pn, Sym *cls) {
  if (!candidate || !pn->rvals.n || !pn->rvals[0] || !pn->rvals[0]->sym || !pn->rvals[0]->sym->is_symbol) return -1;
  cchar *name = pn->rvals[0]->sym->name;
  if (!cg_class_value_attr(cls, name)) return -1;
  MPosition p;
  p.push(1);
  Var *carrier = candidate->args.get(cannonicalize_mposition(p));
  if (!carrier || !carrier->live || !carrier->type || !carrier->type->is_closure_class) return -1;
  name = if1_cannonicalize_string(if1, name);
  for (int k = 0; k < cls->has.n; k++)
    if (cls->has[k] && cls->has[k]->name && if1_cannonicalize_string(if1, cls->has[k]->name) == name &&
        cg_field_live(cls, k))
      return k;
  codegen_fail(pn, "the captured variables of '%s' on class '%s' are not stored (issues/251)", name,
               cls->name ? cls->name : "?");
  return -1;
}

void poly_dispatch_classtag_targets(Fun *candidate, PNode *pn, Vec<cchar *> &directly_owned, Vec<Sym *> &classes,
                                     Vec<int> &slots, Vec<int> &rval_idxs) {
  if (!candidate || !candidate->sym || !candidate->sym->name || !pn) return;
  cchar *method_name = candidate->sym->name;
  MPosition argp;
  argp.push(1);
  bool found = false;
  // On a METHOD send the receiver is the first formal after the selector,
  // and only it is asked. Scanning on past it found `__pyc_None_type__
  // .__eq__(self, x)`'s `x : V` when `self` (None) carries no `__eq__`, so
  // the None method was taken for a V-tag candidate, its nil branch was
  // never emitted, and `None == v` on a {V, None} receiver read a tag
  // through NULL (chull's `fv.vertex[i] != e.endpts[0]`).
  const bool method_send = pn->rvals.n && pn->rvals[0] && pn->rvals[0]->sym && pn->rvals[0]->sym->is_symbol;
  // Is it a method of the selector's name? A wrapper that fills in default
  // arguments is what it wraps (issues/261).
  Fun *method = candidate;
  while (method->wraps) method = method->wraps;
  const bool method_of_name =
      method_send && method->sym->has.n && method->sym->has[0]->must_specialize == pn->rvals[0]->sym;
  for (int pi = 0; pi < candidate->sym->has.n + 2 && !found; pi++) {
    MPosition *cp = cannonicalize_mposition(argp);
    argp.inc();
    Var *argv = candidate->args.get(cp);
    if (!argv || !argv->type) continue;
    Sym *csym = argv->type;
    // The selector's position. A function that is a class attribute's value
    // (issues/250) has itself there, or what carries its captured variables.
    if (method_send && (!pi || csym == sym_symbol)) continue;
    Vec<Sym *> members;  // classes to search: the type itself, or its union members
    bool from_union = csym->type_kind == Type_SUM;
    if (from_union) {
      for (Sym *member : csym->has) if (member) members.add(member);
    } else {
      members.add(csym);
    }
    for (Sym *ccls : members) {
      // A union member that's DIRECTLY, singularly owned by ANOTHER
      // candidate keeps using that candidate's own override -- this
      // candidate's (looser, unioned) match must not steal it.
      if (from_union && ccls->name && directly_owned.set_in(ccls->name)) continue;
      // pyc issues/250: the class defines the name as a value, so its
      // instances have no method slot for it: they call the function the
      // value is, and never a base's method, which the name hides.
      if (method_send && cg_class_value_attr(ccls, pn->rvals[0]->sym->name) &&
          !(pn->rvals.n > 1 && pn->rvals[1]->sym && pn->rvals[1]->sym->aspect)) {
        if (method_of_name) continue;
        if (!cg_class_value_holds(ccls, pn->rvals[0]->sym->name, candidate)) continue;
        classes.add(ccls);
        slots.add(-1);  // a direct call
        rval_idxs.add((int)Position2int(cp->pos[0]) - 1);
        found = true;
        continue;
      }
      // Such a function may accept other classes too (through `super().g`, or
      // a function without a receiver type), but not as this name's method.
      if (method_send && pn->rvals[0]->sym->is_class_value_name && candidate->sym->has.n && !method_of_name) continue;
      int k = cg_method_slot(ccls, method_name, true);
      if (k >= 0) {
        classes.add(ccls);
        slots.add(k);
        rval_idxs.add((int)Position2int(cp->pos[0]) - 1);
        found = true;
      }
    }
    if (method_send) break;
  }
}

static void poly_dispatch_members(Sym *t, Vec<Sym *> &out) {
  if (!t) return;
  if (t->type_kind == Type_SUM) {
    for (Sym *m : t->has)
      if (m) poly_dispatch_members(m, out);
    return;
  }
  out.set_add(t);
}

// Is the function that prototype type `t` holds as attribute `name` the one
// `candidate` is a contour or a clone of?
static bool class_attribute_is(Sym *t, cchar *name, Fun *candidate) {
  bool known = false;
  name = if1_cannonicalize_string(if1, name);
  for (CreationSet *cs : t->creators) {
    AVar *iv = cs ? cs->var_map.get(name) : nullptr;
    if (!iv || !iv->out->n) continue;
    known = true;
    for (CreationSet *c : iv->out->sorted)
      if (c->sym == candidate->sym || (c->sym->ast && c->sym->ast == candidate->sym->ast)) return true;
  }
  return !known;
}

bool poly_dispatch_class_values(Fun *candidate, PNode *pn, Vec<Sym *> &classes, int *rval_idx) {
  if (!candidate || !candidate->sym || !pn || !pn->rvals.n || !pn->rvals[0] || !pn->rvals[0]->sym) return false;
  int ridx = pn->rvals[0]->sym->is_symbol ? 1 : 0;
  Var *recv = ridx < pn->rvals.n ? pn->rvals[ridx] : nullptr;
  if (!recv || !recv->type || recv->type->type_kind != Type_SUM) return false;
  MPosition p;
  p.push(ridx + 1);
  Var *av = candidate->args.get(cannonicalize_mposition(p));
  if (!av || !av->type) return false;
  Vec<Sym *> ms, found;
  poly_dispatch_members(av->type, ms);
  for (Sym *m : ms) {
    if (!m) continue;
    Sym *c = cg_class_arm_of(m);
    if (!c) return false;
    // A classmethod's `cls` is an ordinary parameter, which every class at
    // the call reaches: only those whose attribute is this function call it.
    if (ridx && candidate->sym->is_class_method) {
      Var *pv = cg_meta_proto_var(m);
      if (pv && pv->type && !class_attribute_is(pv->type, pn->rvals[0]->sym->name, candidate)) continue;
    }
    if (!found.in(c)) found.add(c);
  }
  *rval_idx = ridx;
  if (!found.n) return true;  // on a class value, and of none of these classes
  qsort_by_id(found);
  for (Sym *c : found) classes.add(c);
  *rval_idx = ridx;
  return true;
}

bool poly_dispatch_add_class_arms(Fun *candidate, PNode *pn, Vec<Fun *> &plains, Vec<Sym *> &plain_classes,
                                  int *rval_idx) {
  Vec<Sym *> cs;
  if (!poly_dispatch_class_values(candidate, pn, cs, rval_idx)) return false;
  for (Sym *c : cs) {
    int at = -1;
    for (int i = 0; i < plain_classes.n && at < 0; i++)
      if (plain_classes[i] == c) at = i;
    if (at < 0) {
      plains.add(candidate);
      plain_classes.add(c);
    } else if (!identical_c_signature(plains[at], candidate) || !clones_interchangeable(plains[at], candidate))
      codegen_fail(pn, "the class value '%s' does not decide which of two functions this calls (issues/258)",
                   c->name ? c->name : "?");
  }
  return true;
}

void poly_dispatch_refuse_one_value(PNode *pn, Vec<Fun *> &plains, Vec<Sym *> *plain_classes) {
  for (int i = 0; i < plains.n; i++)
    for (int j = 0; j < i; j++)
      if (!(plain_classes && ((*plain_classes)[i] || (*plain_classes)[j])) &&
          cg_value_fun(plains[i]) == cg_value_fun(plains[j]) &&
          (!identical_c_signature(plains[i], plains[j]) || !clones_interchangeable(plains[i], plains[j])))
        codegen_fail(pn, "the value '%s' does not decide which of its two versions this calls (issues/270)",
                     plains[i]->sym && plains[i]->sym->name ? plains[i]->sym->name : "?");
}

void poly_dispatch_coverage(PNode *pn, Var *recv, Fun *nil_fn, Vec<Sym *> &classes, Vec<Fun *> &plains, Vec<Sym *> &plain_classes, Fun *direct,
                            bool *nil_unclaimed, Vec<Sym *> &unclaimed) {
  *nil_unclaimed = false;
  poly_dispatch_refuse_one_value(pn, plains, &plain_classes);
  if (!recv || !recv->type) return;
  Vec<Sym *> ms;
  poly_dispatch_members(recv->type, ms);
  Vec<Sym *> dms;  // what the direct candidate's receiver formal accepts
  if (direct)
    for (MPosition *p : direct->positional_arg_positions) {
      Var *av = direct->args.get(p);
      int i = (int)Position2int(p->pos[0]) - 1;
      if (av && i >= 0 && i < pn->rvals.n && pn->rvals[i] == recv) {
        poly_dispatch_members(av->type, dms);
        // A Var that holds several lists is typed as ONE list Sym minted
        // for it (clone.cc's concretize_var_list_type), which is none of
        // the receiver's members, so ask the analysis what reaches the
        // formal: `print(x)` with x {None, list, list} was refused
        // (ifa/227).
        for (EntrySet *es : direct->ess) {
          AVar *a = es ? es->args.get(p) : nullptr;
          if (!a || !a->out) continue;
          for (CreationSet *cs : a->out->sorted)
            if (cs && cs->type) poly_dispatch_members(cs->type, dms);
        }
        break;
      }
    }
  Vec<cchar *> tags;
  for (Sym *c : classes) {
    Vec<Sym *> fam;
    dispatch_arm_tag_members(pn, c, fam);
    for (Sym *x : fam) tags.add(cg_tag_name(x));
  }
  for (Sym *m : ms) {
    if (!m) continue;
    if (m == sym_nil_type) {
      if (nil_fn || dms.set_in(m)) continue;
      *nil_unclaimed = true;
      continue;
    }
    bool claimed = false;
    if (cg_has_classtag(m)) {
      cchar *tn = cg_tag_name(m);
      for (cchar *t : tags)
        if (!strcmp(t, tn)) { claimed = true; break; }
    }
    for (int i = 0; i < plains.n && !claimed; i++)
      if (plain_classes[i] ? cg_class_arm_of(m) == plain_classes[i]
                           : cg_value_fun(plains[i])->sym == m || cg_value_fun(plains[i])->sym->type == m)
        claimed = true;
    if (!claimed && dms.set_in(m)) claimed = true;
    if (!claimed) unclaimed.add(m);
  }
}

cchar *poly_dispatch_selector(PNode *pn, Vec<Fun *> *candidates) {
  if (pn->rvals.n && pn->rvals[0] && pn->rvals[0]->sym->is_symbol) return pn->rvals[0]->sym->name;
  if (candidates)
    for (Fun *c : *candidates)
      if (c && c->sym && c->sym->name) return c->sym->name;
  return "?";
}

void poly_dispatch_refuse_unclaimed(PNode *pn, cchar *selector, Vec<Sym *> &unclaimed) {
  std::string names;
  for (Sym *m : unclaimed) {
    if (names.size()) names += ", ";
    names += m->name ? m->name : "(anonymous)";
    names += " (";
    names += cg_get_string(m) ? cg_get_string(m) : "no C type";
    names += ")";
  }
  codegen_fail(pn,
               "the dispatch of '%s' has no arm for receiver type(s) %s: no tag compare, None test or direct "
               "candidate claims them (ifa/102)",
               selector ? selector : "?", names.c_str());
}

bool poly_dispatch_is_nil_receiver(Fun *candidate, PNode *pn, int *rval_idx) {
  if (!candidate || !candidate->sym || !pn) return false;
  MPosition np;
  np.push(1);
  for (int pi = 0; pi < candidate->sym->has.n + 2; pi++) {
    MPosition *cp = cannonicalize_mposition(np);
    np.inc();
    Var *argv = candidate->args.get(cp);
    if (!argv || !argv->type) continue;
    // The receiver is the method's own `self`, not any formal that is
    // None: `str.__eq__(self, x)` with x None is a str method, and calling
    // it the None arm left a {None, str} receiver with two None arms
    // (a set of `(int, Optional[str])` tuples).
    if (candidate->sym->self && argv->sym != candidate->sym->self) continue;
    if (argv->type == sym_nil_type) {
      if (rval_idx) *rval_idx = (int)Position2int(cp->pos[0]) - 1;
      return true;
    }
  }
  return false;
}

// ifa/185: is `t` a tuple type, record or list layout? Tuples have no
// classtag (cg_has_classtag), so they are recognised by their creators,
// the way cg_has_classtag recognises a list.
static bool cg_is_tuple_type(Sym *t) {
  if (!t || !t->creators.n) return false;
  Sym *k = t->creators[0]->sym;
  if (k == sym_tuple || (k && k->type == sym_tuple)) return true;
  // issues/220: an instance of a tuple subclass (a NamedTuple).
  return is_tuple_instance_cs(t->creators[0]);
}

// See codegen_common.h.
bool cg_tuple_type_fixed_arity(Sym *t) {
  if (!cg_is_tuple_type(t)) return false;
  for (CreationSet *cs : t->creators)
    if (cs && (cs->no_static_arity || cs->static_arity < 0)) return false;
  return true;
}

// Can a runtime length test discriminate `v`'s values? Every member of its
// type must be a tuple or None.
static bool arity_testable_operand(Var *v) {
  Sym *t = v ? v->type : nullptr;
  if (!t) return false;
  if (t->type_kind != Type_SUM) return cg_is_tuple_type(t);
  for (Sym *m : t->has)
    if (m && m != sym_nil_type && !cg_is_tuple_type(m)) return false;
  return true;
}

static bool operand_may_be_nil(Var *v) {
  Sym *t = v ? v->type : nullptr;
  if (!t) return false;
  if (t == sym_nil_type) return true;
  if (t->type_kind != Type_SUM) return false;
  for (Sym *m : t->has)
    if (m == sym_nil_type) return true;
  return false;
}

// A list's layout: the shared header a tuple also has (pyc_c_runtime.h).
static bool cg_is_list_type(Sym *t) { return t && t->creators.n && t->creators[0]->sym == sym_list; }

// Every member of `v`'s type a list, a tuple or None: its header can be
// tested (ifa/102).
static bool layout_testable_operand(Var *v) {
  Sym *t = v ? v->type : nullptr;
  if (!t) return false;
  if (t->type_kind != Type_SUM) return cg_is_tuple_type(t) || cg_is_list_type(t);
  for (Sym *m : t->has)
    if (!m || (m != sym_nil_type && !cg_is_tuple_type(m) && !cg_is_list_type(m))) return false;
  return true;
}

// The header kinds a formal covers (LAYOUT_* bits), or -1 when it covers
// something that is not a list or a tuple.
static int formal_layout_mask(Var *av) {
  if (!av || !av->type) return -1;
  Vec<Sym *> ms;
  if (av->type->type_kind == Type_SUM) for (Sym *m : av->type->has) ms.add(m);
  else ms.add(av->type);
  int mask = 0;
  for (Sym *m : ms) {
    if (!m || m == sym_nil_type) return -1;
    if (cg_tuple_type_fixed_arity(m)) mask |= LAYOUT_FIXED_TUPLE;
    else if (cg_is_tuple_type(m)) mask |= LAYOUT_DYNAMIC_TUPLE;
    else if (cg_is_list_type(m)) mask |= LAYOUT_LIST;
    else return -1;
  }
  return mask;
}

// ifa/102: the layout plan (see codegen_common.h). Each candidate's
// receiver formal decides its case: a None method, or every member a
// set of the three header kinds (fixed-arity tuple, dynamic tuple, list).
// Every case is tested positively, so a value whose header carries no
// expected mark falls to the "no branch matched" assert instead of a
// wrong arm. Refuses
// when the receiver can hold anything else, when the candidates disagree
// on which operand is the receiver, or when two cases share a test.
static bool poly_dispatch_layout_plan(PNode *pn, Vec<Fun *> *fns, Vec<ArityDispatchCase *> &cases) {
  const bool dbg = getenv("PYC_DBG_ARITYDISPATCH") != nullptr;
  auto refuse = [&](cchar *why) {
    if (dbg) fprintf(stderr, "ARITYDISPATCH layout refuse pn=%d: %s\n", pn->id, why);
    return false;
  };
  int recv = -1, covered = 0;
  bool nil_case = false;
  Vec<ArityDispatchCase *> out;
  for (Fun *f : *fns) {
    if (!f) return false;
    Var *av = nullptr;
    int ridx = -1;
    for (MPosition *p : f->positional_arg_positions) {
      Var *a = f->args.get(p);
      if (!a || !a->sym || p->pos.n != 1) continue;
      int i = (int)Position2int(p->pos[0]) - 1;
      if (i < 0 || i >= pn->rvals.n || !pn->rvals[i]) return false;
      if (pn->rvals[i]->sym->is_symbol) continue;  // the selector
      av = a;
      ridx = i;
      break;
    }
    if (!av || !av->type) return false;
    if (recv < 0) {
      recv = ridx;
      if (!layout_testable_operand(pn->rvals[recv])) return refuse("receiver is not lists, tuples and None");
    } else if (ridx != recv)
      return false;
    int test;
    if (av->type == sym_nil_type) {
      if (nil_case) return false;
      nil_case = true;
      test = -3;
    } else {
      // The kinds this candidate's receiver formal covers.
      int mask = formal_layout_mask(av);
      if (mask < 0) return refuse("formal member is not a list or tuple");
      if (!mask || (mask & covered)) return refuse("two candidates cover one kind");  // two candidates for one kind: no test separates them
      covered |= mask;
      test = layout_test(mask);
    }
    ArityDispatchCase *c = new ArityDispatchCase;
    c->fun = f;
    c->tests.add({ridx, test});
    out.add(c);
  }
  // One non-None candidate needs no header test: a null test and a direct
  // call decide it (the classtag machinery's nil-tested route).
  if (out.n - (nil_case ? 1 : 0) < 2) return refuse("fewer than two non-None candidates");
  // The null test first, so the header reads after it are null-safe.
  for (ArityDispatchCase *c : out) if (c->tests[0].arity == -3) cases.add(c);
  for (ArityDispatchCase *c : out) if (c->tests[0].arity != -3) cases.add(c);
  if (getenv("PYC_DBG_ARITYDISPATCH")) fprintf(stderr, "ARITYDISPATCH layout plan pn=%d cases=%d\n", pn->id, cases.n);
  return true;
}

// issues/219: the classes a formal may hold (the members of a sum), or
// false if one of them carries no class tag.
static bool formal_tagged_classes(Var *av, Vec<Sym *> &out) {
  if (!av || !av->type) return false;
  if (av->type->type_kind == Type_SUM) {
    for (Sym *m : av->type->has) out.add(m);
  } else
    out.add(av->type);
  for (Sym *m : out)
    if (!cg_has_classtag(m)) return false;
  return out.n > 0;
}

// issues/276: may the call `pn` in `f` send every call whose argument at `p`
// has concrete type `t` to clone `g`? Yes when `g` was analysed with all of
// that type the call passes there, and with all it passes at every OTHER
// position, since `t` says nothing about those: `self.visit(node)` has one
// class of `self` for every clone, and `node` chooses. The type alone is not
// enough at `p` either: two CreationSets of one type can differ in what is
// known of their contents.
static bool clone_analysed_with(Fun *f, PNode *pn, Fun *g, MPosition *p, Sym *t) {
  bool matched = false;
  for (Fun *c : *f->calls.get(pn))
    if (c)
      for (EntrySet *es : c->ess)
        if (es)
          for (AEdge *e : es->edges) {
            if (!e || !e->from || !e->pnode || e->pnode->code != pn->code || !f->ess.in(e->from)) continue;
            for (MPosition *q : g->positional_arg_positions) {
              AVar *a = e->args.get(q);
              if (!a || !a->out) continue;
              if (q == p) matched = true;
              for (CreationSet *cs : a->out->sorted) {
                if (!cs || (q == p && (cs->type ? cs->type : cs->sym) != t)) continue;
                bool in = false;
                for (EntrySet *ge : g->ess) {
                  AVar *ga = ge ? ge->args.get(q) : nullptr;
                  if (ga && ga->out && ga->out->set_in(cs)) { in = true; break; }
                }
                if (!in) return false;
              }
            }
          }
  return matched;
}

// issues/219, 276: which of `fns`, clones of one function, takes an argument
// of concrete type `t` at `p`: its index, or -1. Several can, when the
// analysis bound the call to overlapping contours; one that was analysed with
// all the call can pass then is right, and so is any when they are the same
// program. The tag plan and the dispatch both ask here.
static int clone_for_arg_type(Fun *f, PNode *pn, Vec<Fun *> *fns, MPosition *p, Sym *t) {
  Vec<int> takers;
  for (int k = 0; k < fns->n; k++) {
    Var *av = (*fns)[k]->args.get(p);
    if (!av || !av->type) continue;
    if (av->type == t || (av->type->type_kind == Type_SUM && av->type->has.in(t))) takers.add(k);
  }
  if (!takers.n) return -1;
  if (takers.n == 1) return takers[0];
  for (int k : takers)
    if (clone_analysed_with(f, pn, (*fns)[k], p, t)) return k;
  for (int i = 1; i < takers.n; i++)
    if (!identical_c_signature((*fns)[takers[0]], (*fns)[takers[i]]) ||
        !clones_interchangeable((*fns)[takers[0]], (*fns)[takers[i]]))
      return -1;
  return takers[0];
}

// Does a type in `passed` with tag `t` have a clone in `fns` that takes it, so
// that no other type sharing the tag has to stand in for it?
static bool tag_is_passed(Vec<Sym *> &passed, cchar *t, Vec<Fun *> *fns, MPosition *p) {
  for (Sym *m : passed) {
    if (!m || !cg_has_classtag(m) || strcmp(cg_tag_name(m), t)) continue;
    for (Fun *g : *fns) {
      Var *av = g->args.get(p);
      if (av && av->type && (av->type == m || (av->type->type_kind == Type_SUM && av->type->has.in(m)))) return true;
    }
  }
  return false;
}

// issues/219: clones of ONE function, chosen by the class of an ARGUMENT
// (`self.visit(node)` with `node` a union of node classes, where the
// analysis split `visit` by node class so each knows its node's
// attributes). The receiver is the same object for all of them, so its tag
// and slot cannot choose (ifa/121's ambiguous arm); the argument's tag can,
// when the clones' formals there hold disjoint tagged classes that together
// cover what the call passes. Each case tests that tag and calls its clone
// directly. Refuses anything else, so receiver polymorphism keeps its own
// dispatch.
static bool poly_dispatch_class_plan(Fun *f, PNode *pn, Vec<Fun *> *fns, Vec<ArityDispatchCase *> &cases) {
  const bool dbg = getenv("PYC_DBG_ARITYDISPATCH") != nullptr;
  auto refuse = [&](cchar *why) {
    if (dbg) fprintf(stderr, "ARITYDISPATCH class refuse pn=%d: %s\n", pn->id, why);
    return false;
  };
  Fun *f0 = (*fns)[0];
  for (Fun *g : *fns)
    if (!g || g->sym != f0->sym) return refuse("candidates are not clones of one function");
  // The call-site operands each candidate's formals read, in position order.
  int receiver = -1;
  for (MPosition *p : f0->positional_arg_positions) {
    if (p->pos.n != 1) continue;
    int i = (int)Position2int(p->pos[0]) - 1;
    if (i < 0 || i >= pn->rvals.n || !pn->rvals[i] || pn->rvals[i]->sym->is_symbol) continue;
    if (receiver < 0) receiver = i;
    Sym *at = pn->rvals[i]->type;
    if (!at) continue;
    Vec<Sym *> passed;
    if (at->type_kind == Type_SUM) for (Sym *m : at->has) passed.add(m);
    else passed.add(at);
    // Does the argument at i choose the clone?
    Vec<Vec<Sym *> *> tags;
    Vec<cchar *> all;
    bool ok = true;
    // pyc issues/225: a clone whose formal is None and nothing else (the
    // class partition gives None a part of its own) is chosen by a null
    // test, emitted first, so the tag reads after it are null-safe.
    int nil_clone = -1;
    for (int k = 0; k < fns->n; k++) {
      Vec<Sym *> cls;
      Var *fv = (*fns)[k]->args.get(p);
      if (fv && fv->type == sym_nil_type) {
        if (nil_clone >= 0) { ok = false; break; }
        nil_clone = tags.n;
        tags.add(nullptr);
        continue;
      }
      if (!formal_tagged_classes(fv, cls)) {
        ok = false;
        break;
      }
      Vec<Sym *> *ts = new Vec<Sym *>;
      Vec<cchar *> mine;
      for (Sym *m : cls) {
        int to = clone_for_arg_type(f, pn, fns, p, m);
        const bool is_passed = passed.in(m);
        if (to < 0 && is_passed) ok = false;
        if (to != k) continue;
        cchar *t = if1_cannonicalize_string(if1, cg_tag_name(m));
        // A type this call never passes needs no test, and may share its tag
        // with one it does pass, or with another it never passes (issues/276).
        if (!is_passed && (all.set_in((char *)t) || tag_is_passed(passed, t, fns, p))) continue;
        if (mine.set_in((char *)t)) continue;  // clones sharing a tag: one test
        mine.set_add((char *)t);
        if (all.set_in((char *)t)) ok = false;  // two clones take one class
        else all.set_add((char *)t);
        ts->add(m);
      }
      tags.add(ts);
    }
    if (!ok) continue;
    // Everything the call passes there must reach one of them.
    for (Sym *m : passed) {
      if (m == sym_nil_type) {
        if (nil_clone < 0) ok = false;
        continue;
      }
      if (!cg_has_classtag(m) || !all.set_in((char *)if1_cannonicalize_string(if1, cg_tag_name(m)))) ok = false;
    }
    // A None clone and one other: the nil-tested direct route decides it.
    if (ok && nil_clone >= 0 && fns->n - 1 < 2 && !all.n) ok = false;
    if (!ok) {
      if (dbg) {
        fprintf(stderr, "ARITYDISPATCH class pn=%d: operand %d passes a class no clone takes; passed:", pn->id, i);
        for (Sym *m : passed) fprintf(stderr, " %s#%d(%s)", m->name ? m->name : "?", m->id, cg_has_classtag(m) ? cg_tag_name(m) : "untagged");
        fprintf(stderr, " | clones:");
        for (cchar *t : all) if (t) fprintf(stderr, " %s", t);
        fprintf(stderr, "\n");
      }
      continue;
    }
    if (i == receiver) return refuse("the receiver chooses: receiver dispatch");
    if (nil_clone >= 0) {
      ArityDispatchCase *c = new ArityDispatchCase;
      c->fun = (*fns)[nil_clone];
      c->tests.add({i, -3});
      cases.add(c);
    }
    for (int k = 0; k < fns->n; k++) {
      if (k == nil_clone || !tags[k]->n) continue;
      ArityDispatchCase *c = new ArityDispatchCase;
      c->fun = (*fns)[k];
      ArityDispatchTest t;
      t.ridx = i;
      t.arity = ARITY_CLASSTAG;
      t.tags = tags[k];
      c->tests.add(t);
      cases.add(c);
    }
    if (dbg) fprintf(stderr, "ARITYDISPATCH class plan pn=%d operand=%d cases=%d\n", pn->id, i, cases.n);
    return true;
  }
  return refuse("no argument's class separates the clones");
}

// See codegen_common.h.
bool poly_dispatch_arity_plan(Fun *caller, PNode *pn, Vec<Fun *> *fns, Vec<ArityDispatchCase *> &cases) {
  if (!pn || !fns || fns->n < 2) return false;
  bool any = false;
  for (Fun *f : *fns) {
    if (!f) return false;
    for (MPosition *p : f->positional_arg_positions) {
      Var *av = f->args.get(p);
      if (av && av->sym && av->sym->dispatch_arity != -1) any = true;
    }
  }
  if (getenv("PYC_DBG_ARITYDISPATCH")) {
    fprintf(stderr, "ARITYDISPATCH pn=%d fns=%d any=%d:", pn->id, fns->n, any);
    for (Fun *f : *fns) {
      fprintf(stderr, " [%s", f->sym->name ? f->sym->name : "?");
      for (MPosition *p : f->positional_arg_positions) {
        Var *av = f->args.get(p);
        fprintf(stderr, " %d", av && av->sym ? av->sym->dispatch_arity : -9);
      }
      fprintf(stderr, "]");
    }
    fprintf(stderr, "\n");
  }
  if (!any) return poly_dispatch_layout_plan(pn, fns, cases) || poly_dispatch_class_plan(caller, pn, fns, cases);
  Vec<int> nlen, ndyn;
  for (Fun *f : *fns) {
    ArityDispatchCase *c = new ArityDispatchCase;
    c->fun = f;
    int len_tests = 0, dyn_tests = 0;
    for (MPosition *p : f->positional_arg_positions) {
      Var *av = f->args.get(p);
      if (!av || !av->sym || p->pos.n != 1) continue;
      int ridx = (int)Position2int(p->pos[0]) - 1;
      if (ridx < 0 || ridx >= pn->rvals.n || !pn->rvals[ridx]) return false;
      if (pn->rvals[ridx]->sym->is_symbol) continue;  // the selector
      Sym *fs = av->sym;
      int a = fs->dispatch_arity;
      bool typed = fs->must_specialize && !fs->must_specialize->is_symbol;
      bool nil_formal = av->type == sym_nil_type;  // a None method (poly_dispatch_is_nil_receiver)
      if (a == -1 && !typed && !nil_formal) continue;
      // ifa/102: an operand that may also hold a LIST. A length test still
      // separates a fixed-arity tuple (it requires the fixed bit, which a
      // list never has), but "non-null", "no fixed arity" and an untested
      // case would each take a list too, so those become layout tests on
      // what this candidate's formal covers.
      bool lists = false;
      if (!arity_testable_operand(pn->rvals[ridx]) && layout_testable_operand(pn->rvals[ridx])) lists = true;
      else if (!arity_testable_operand(pn->rvals[ridx])) {
        if (getenv("PYC_DBG_ARITYDISPATCH")) {
          Sym *t = pn->rvals[ridx]->type;
          fprintf(stderr, "ARITYDISPATCH refuse: operand %d not tuple|None:", ridx);
          if (t && t->type_kind == Type_SUM) for (Sym *m : t->has) fprintf(stderr, " %s(kind=%d,cr=%d)", m && m->name ? m->name : "?", m ? m->type_kind : -1, m ? m->creators.n : -1);
          else fprintf(stderr, " %s(kind=%d,cr=%d)", t && t->name ? t->name : "?", t ? t->type_kind : -1, t ? t->creators.n : -1);
          fprintf(stderr, "\n");
        }
        return false;
      }
      if (nil_formal) {
        c->tests.add({ridx, -3});
        len_tests++;  // as discriminating as a length
      } else if (a >= 0) {
        c->tests.add({ridx, a});
        len_tests++;
      } else if (lists) {
        int m = formal_layout_mask(av);
        if (m <= 0) return false;
        c->tests.add({ridx, layout_test(m)});
        dyn_tests++;
      } else if (a == DISPATCH_ARITY_DYNAMIC) {
        c->tests.add({ridx, -2});
        dyn_tests++;
      } else if (operand_may_be_nil(pn->rvals[ridx]))
        c->tests.add({ridx, -1});  // a non-null test is vacuous on an operand that cannot be None
    }
    // Most constrained first: by length tests, then by "no fixed arity"
    // tests, then by test count.
    int at = cases.n;
    while (at > 0 && (nlen[at - 1] < len_tests ||
                      (nlen[at - 1] == len_tests && (ndyn[at - 1] < dyn_tests ||
                                                     (ndyn[at - 1] == dyn_tests &&
                                                      cases[at - 1]->tests.n < c->tests.n)))))
      at--;
    cases.insert(at, c);
    nlen.insert(at, len_tests);
    ndyn.insert(at, dyn_tests);
  }
  // A case with no tests takes every value that reaches it, so one before
  // the last would hide the rest: refuse rather than guess. (Taking the
  // general case for every tuple was tried before the fixed-arity bit and
  // is unsound -- its body re-dispatches on values FA never typed it for.)
  for (int i = 0; i + 1 < cases.n; i++)
    if (!cases[i]->tests.n) {
      if (getenv("PYC_DBG_ARITYDISPATCH")) fprintf(stderr, "ARITYDISPATCH refuse: untested case %d is not last\n", i);
      return false;
    }
  // Two cases whose tests are identical cannot be told apart at run time.
  for (int i = 0; i < cases.n; i++)
    for (int j = i + 1; j < cases.n; j++) {
      if (cases[i]->tests.n != cases[j]->tests.n) continue;
      bool same = true;
      for (int k = 0; k < cases[i]->tests.n && same; k++) {
        bool found = false;
        for (int l = 0; l < cases[j]->tests.n; l++)
          if (cases[i]->tests[k].ridx == cases[j]->tests[l].ridx && cases[i]->tests[k].arity == cases[j]->tests[l].arity)
            found = true;
        same = found;
      }
      if (same) {
        if (getenv("PYC_DBG_ARITYDISPATCH")) fprintf(stderr, "ARITYDISPATCH refuse: cases %d and %d indistinguishable\n", i, j);
        return false;
      }
    }
  return true;
}

// issues/048, issues/171: a send whose receiver is a {None, scalar} union.
// None is a null pointer and a scalar reaches the same slot bit-for-bit,
// so a null test cannot tell None from 0/0.0/False: the dispatch has no
// representation. Returns the scalar member (and the selector name via
// *sel_out) when a nil-receiver candidate of `pn` meets such a receiver,
// nullptr otherwise. Truthiness selectors are exempt: there None and zero
// give the same answer, so the conflation is invisible (genetic2's
// `if f():` on an implicit-None return).
//
// Shared by both backends so they refuse with the same diagnostic; the C
// backend used to fall through to a generic "unable to resolve" here.
Sym *poly_dispatch_nil_scalar_receiver(PNode *pn, Vec<Fun *> *cands, Var *recv_var, cchar **sel_out) {
  if (!pn) return nullptr;
  if (!recv_var && cands) {
    for (Fun *c : *cands) {
      int idx = -1;
      if (c && poly_dispatch_is_nil_receiver(c, pn, &idx) && idx >= 0 && idx < pn->rvals.n) {
        recv_var = pn->rvals[idx];
        break;
      }
    }
  }
  if (!recv_var || !recv_var->type || recv_var->type->type_kind != Type_SUM) return nullptr;
  if (cg_nil_scalar(recv_var->type)) return nullptr;  // represented with a None flag
  bool has_nil = false;
  Sym *scalar_member = nullptr;
  for (Sym *m : recv_var->type->has) {
    if (!m) continue;
    if (m == sym_nil_type) has_nil = true;
    else if (m->num_kind) scalar_member = m;
  }
  if (!has_nil || !scalar_member) return nullptr;
  cchar *sel = (pn->rvals.n && pn->rvals[0]->sym->is_symbol) ? pn->rvals[0]->sym->name : nullptr;
  if (sel && (!strcmp(sel, "__pyc_to_bool__") || !strcmp(sel, "__bool__") || !strcmp(sel, "__not__")))
    return nullptr;
  if (sel_out) *sel_out = sel;
  return scalar_member;
}

// -------------------------------------------------------------
// Process invocation
// -------------------------------------------------------------

void codegen_split_flags(cchar *flags, Vec<cchar *> &out) {
  if (!flags) return;
  for (cchar *p = flags; *p;) {
    while (*p == ' ' || *p == '\t' || *p == '\n') p++;
    cchar *e = p;
    while (*e && *e != ' ' && *e != '\t' && *e != '\n') e++;
    if (e > p) out.add(dupstr(p, e));
    p = e;
  }
}

int codegen_spawn(const char *file, char *const argv[]) {
  pid_t pid = 0;
  int rc = posix_spawnp(&pid, file, nullptr, nullptr, argv, environ);
  if (rc != 0) {
    fail("codegen_spawn: posix_spawnp failed for %s: errno=%d", file, rc);
    return -1;
  }
  int status = 0;
  if (waitpid(pid, &status, 0) < 0) {
    fail("codegen_spawn: waitpid failed for %s pid %d", file, (int)pid);
    return -1;
  }
  if (WIFEXITED(status)) return WEXITSTATUS(status);
  return -1;
}

// -------------------------------------------------------------
// Type-string assignment pass
// -------------------------------------------------------------

void assign_fun_cg_strings(FA *fa, bool annotate, Vec<Var *> *globals) {
  int f_index = 0;
  for (Fun *f : fa->funs) {
    if (!f->live) continue;
    char s[100];
    if (annotate && f->sym->name) {
      if (f->sym->has.n > 1 && f->sym->has[1]->must_specialize)
        snprintf(s, sizeof(s), "_CG_f_%d_%d/*%s::%s*/", f->sym->id, f_index,
                 f->sym->has[1]->must_specialize->name, f->sym->name);
      else
        snprintf(s, sizeof(s), "_CG_f_%d_%d/*%s*/", f->sym->id, f_index, f->sym->name);
    } else {
      snprintf(s, sizeof(s), "_CG_f_%d_%d", f->sym->id, f_index);
    }
    cg_set_string(f, dupstr(s));
    snprintf(s, sizeof(s), "_CG_pf%d", f_index);
    cg_set_structural_string(f, dupstr(s));
    cg_set_string(f->sym, cg_get_structural_string(f));
    f_index++;
    if (globals && f->sym->var) globals->set_add(f->sym->var);
  }
}

void assign_type_cg_strings_pass1(Vec<Sym *> &allsyms, FILE *fp) {
  // ifa/124: clone.cc gives a container group with an element its own copy
  // of the builtin's type sym (`list` -> a new `list`), and it does so before
  // codegen names the builtins (`_CG_list`), so the copy has no C name and
  // fell to `_CG_any` below: `xs = [1, 2]; xs.append(3)` declared xs
  // `_CG_any`, and --refuse-imprecise reported it as untyped. A copy keeps
  // its builtin's meta type, so a primitive type with no name of its own
  // takes the name of the named primitive of the same meta type -- the same
  // class, hence the same representation.
  Map<Sym *, cchar *> primitive_name;
  for (Sym *s : allsyms)
    if (s->type_kind == Type_PRIMITIVE && !s->num_kind && s->meta_type && cg_get_string(s))
      primitive_name.put(s->meta_type, cg_get_string(s));
  for (Sym *s : allsyms) {
    if (s->num_kind) {
      cg_set_string(s, num_string(s));
    } else if (s->is_symbol) {
      cg_set_string(s, "_CG_symbol");
    } else if (!cg_get_string(s)) {
      switch (s->type_kind) {
        default:
          if (cchar *n = (s->type_kind == Type_PRIMITIVE && s->meta_type) ? primitive_name.get(s->meta_type) : nullptr)
            cg_set_string(s, n);
          else
            cg_set_string(s, dupstr("_CG_any"));
          break;
        case Type_FUN:
          if (s->fun) break;
        // fall through
        case Type_RECORD: {
          if (s->has.n) {
            char ss[100];
            if (fp) {
              fprintf(fp, "/* %s */ struct _CG_s%d; ", s->name ? s->name : "", s->id);
              fprintf(fp, "typedef struct _CG_s%d *_CG_ps%d;\n", s->id, s->id);
            }
            snprintf(ss, sizeof(ss), "_CG_ps%d", s->id);
            cg_set_string(s, dupstr(ss));
          } else {
            cg_set_string(s, "_CG_void");
          }
          break;
        }
      }
    }
  }
}

// -------------------------------------------------------------
// Failure reporting with PNode / Var context (phase 5.3)
// -------------------------------------------------------------

bool codegen_makes_unused_closure(PNode *pn) {
  if (!pn || pn->prim || pn->lvals.n != 1 || !pn->lvals[0] || pn->lvals[0]->type) return false;
  form_AVarMapElem(x, pn->lvals[0]->avars) if (x->value && x->value->unused_closures) return true;
  return false;
}

void codegen_unresolved_send(PNode *pn, Vec<Fun *> *candidates, cchar *why) {
  static int stub = -1;
  if (stub < 0) {
    cchar *e = getenv("PYC_DISPATCH_STUB");
    stub = e && atoi(e);
  }
  if (stub) return;
  // Names are for the human reading the diagnostic only.
  cchar *sel = "?";
  if (pn && pn->rvals.n && pn->rvals[0] && pn->rvals[0]->sym && pn->rvals[0]->sym->is_symbol && pn->rvals[0]->sym->name)
    sel = pn->rvals[0]->sym->name;
  std::string cands;
  if (candidates)
    for (Fun *f : *candidates) {
      if (!f || !f->sym) continue;
      Sym *cls = f->sym->has.n > 1 && f->sym->has[1] ? f->sym->has[1]->must_specialize : nullptr;
      if (!cands.empty()) cands += ", ";
      if (cls && cls->name) cands += std::string(cls->name) + ".";
      cands += f->sym->name ? f->sym->name : "?";
    }
  if (cands.empty()) cands = "none";
  codegen_fail(pn, "cannot resolve the call to '%s' (candidates: %s): %s. pyc refuses it rather than emit a run-time "
               "stub (ifa/102)", sel, cands.c_str(), why);
}

void codegen_fail(PNode *n, cchar *fmt, ...) {
  fflush(stdout);
  fflush(stderr);

  char msg[1024];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(msg, sizeof(msg), fmt, ap);
  va_end(ap);

  if (n && n->code && n->code->ast)
    fprintf(stderr, "%s:%d: codegen: %s\n", n->code->pathname(), n->code->line(), msg);
  else
    fprintf(stderr, "fail: codegen: %s\n", msg);
  exit(1);
}

void codegen_fail(Var *v, cchar *fmt, ...) {
  fflush(stdout);
  fflush(stderr);

  char msg[1024];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(msg, sizeof(msg), fmt, ap);
  va_end(ap);

  if (v && v->sym && v->sym->ast)
    fprintf(stderr, "%s:%d: codegen: %s\n", v->sym->pathname(), v->sym->line(), msg);
  else if (v && v->def && v->def->code && v->def->code->ast)
    fprintf(stderr, "%s:%d: codegen: %s\n", v->def->code->pathname(), v->def->code->line(), msg);
  else
    fprintf(stderr, "fail: codegen: %s\n", msg);
  exit(1);
}

void assign_type_cg_strings_pass2(Vec<Sym *> &allsyms) {
  for (Sym *s : allsyms) {
    if (s->fun) {
      cg_set_string(s, cg_get_structural_string(s->fun));
    } else if (s->is_symbol) {
      cg_set_string(s, cg_get_string(sym_symbol));
    }
    if (Sym *sc = cg_nil_scalar(s)) {  // issues/048
      char buf[256];
      snprintf(buf, sizeof(buf), "_CG_opt<%s>", cg_get_string(sc));
      cg_set_string(s, dupstr(buf));
    } else if (s->type_kind == Type_SUM && s->has.n == 2) {
      if (s->has[0] == sym_nil_type)
        cg_set_string(s, cg_get_string(s->has[1]));
      else if (s->has[1] == sym_nil_type)
        cg_set_string(s, cg_get_string(s->has[0]));
    }
  }
}

// issue 077: the binary operators emit_send_binop owns, on both backends.
// Needed up front (not just as the hook's own dispatch) because LLVM's
// type-mismatch guard must only fire for operators that hook is
// responsible for -- emit_send_binop is called for EVERY prim send
// (virtual_cg_emit_send's chain), and an unrelated one (e.g.
// P_prim_primitive, a generic "call this by name" node whose "operands"
// aren't a same-typed pair by design) reaches it too, on its way to the
// emitter that owns it. Checking types before confirming membership
// false-positived on ~200 corpus programs in testing.
bool cg_binop_family(int idx) {
  switch (idx) {
    case P_prim_add:
    case P_prim_subtract:
    case P_prim_mult:
    case P_prim_div:
    case P_prim_mod:
    case P_prim_lsh:
    case P_prim_rsh:
    case P_prim_and:
    case P_prim_or:
    case P_prim_xor:
    case P_prim_less:
    case P_prim_lessorequal:
    case P_prim_greater:
    case P_prim_greaterorequal:
    case P_prim_equal:
    case P_prim_notequal:
      return true;
    default:
      return false;
  }
}

bool cg_unaryop_prim(int idx) { return idx == P_prim_lnot || idx == P_prim_minus || idx == P_prim_not; }

// issues/219 -- see codegen_common.h.
static Map<Sym *, Vec<cchar *> *> cg_unset_checked;    // class family -> field names
static Map<Sym *, Vec<cchar *> *> cg_unset_unchecked;  // family -> fields some plain read reads
static bool cg_unset_planned = false;

static bool cg_family_may_lack(Sym *fam, cchar *name) {
  Sym *proto = fam ? fam->self : nullptr;
  if (!proto || proto == fam || !proto->unset_analyzed || !name) return false;
  return !proto->construction_set_fields.set_in((char *)if1_cannonicalize_string(if1, name));
}

static cchar *cg_selector_name(PNode *n) {
  Sym *sel = n->rvals.n > 3 ? n->rvals[3]->sym : nullptr;
  if (!sel) return nullptr;
  return sel->name ? sel->name : sel->constant;
}

Fun *cg_unset_raiser(Fun *f, PNode *n) {
  if (!n || !n->prim || !n->prim->raiser || n->prim->index != P_prim_period) return nullptr;
  Vec<Fun *> *c = f->calls.get(n);
  if (!c || !c->n) return nullptr;
  if (c->n != 1 || !c->v[0]) {
    codegen_fail(n, "a checked attribute read whose raiser did not resolve to one function (issues/219)");
    return nullptr;
  }
  return c->v[0];
}

// issues/219: the answer of `has_attr` for one receiver type, and the
// field's index when it is the field's set state.
static int cg_has_attr_answer(Sym *m, cchar *name, int *index) {
  *index = -1;
  if (!m || m == sym_nil_type || !name) return CG_HAS_NO;
  if (m->is_meta_type) {  // a class value: its class's attributes (cs_has_member)
    Sym *cls = m->meta_type, *proto = cls ? cls->self : nullptr;
    if (proto && proto != cls && proto->unset_analyzed)
      return proto->class_attrs.set_in((char *)name) || if1->callback->has_computed_member(cls, name) ? CG_HAS_YES
                                                                                                      : CG_HAS_NO;
    if (cls)
      for (Sym *x : cls->has)
        if (x && x->name == name) return CG_HAS_YES;
    return CG_HAS_NO;
  }
  int fi = -1;
  for (int i = 0; i < m->has.n && fi < 0; i++)
    if (m->has[i] && m->has[i]->name == name) fi = i;
  if (fi < 0) {  // cs_has_member; the methods are the class's, not its clone's
    Sym *cls = cg_tag_family(m);
    if (!cls) cls = m;
    return type_has_method(cls, name) || if1->callback->has_computed_member(cls, name) ? CG_HAS_YES : CG_HAS_NO;
  }
  if (m->type_kind != Type_RECORD || !cg_family_may_lack(cg_tag_family(m), name)) return CG_HAS_YES;
  // A field this clone never holds (no type) is never set in it.
  if (!m->has[fi]->type) return CG_HAS_NO;
  *index = fi;
  return CG_HAS_TEST;
}

void cg_plan_unset_fields(FA *fa) {
  if (cg_unset_planned) return;
  cg_unset_planned = true;
  for (Fun *f : fa->funs)
    for (PNode *p : f->fa_all_PNodes) {
      if (!p->live || !p->fa_live || !p->prim) continue;
      // issues/219: `has_attr` tests a field's set state as a checked read
      // does, so the field is tracked for it too.
      bool has_attr = p->prim->index == P_prim_has_attr;
      if (!has_attr && (!p->prim->raiser || p->prim->index != P_prim_period || !f->calls.get(p))) continue;
      cchar *name = cg_selector_name(p);
      Sym *rt = p->rvals[has_attr ? 2 : 1]->type;
      if (!name || !rt) continue;
      name = if1_cannonicalize_string(if1, name);
      Vec<Sym *> ms;
      if (rt->type_kind == Type_SUM)
        for (Sym *m : rt->has) ms.add(m);
      else
        ms.add(rt);
      for (Sym *m : ms) {
        if (!m || m->type_kind != Type_RECORD) continue;
        Sym *fam = cg_tag_family(m);
        if (!cg_family_may_lack(fam, name)) continue;
        Vec<cchar *> *v = cg_unset_checked.get(fam);
        if (!v) cg_unset_checked.put(fam, (v = new Vec<cchar *>));
        v->set_add((char *)name);
      }
    }
  // A tracked field that some read reads WITHOUT a check (a read FA proved
  // safe in its contour, or one emitted by no checked prim) cannot hold the
  // sentinel: that read would take it for a value.
  for (Fun *f : fa->funs)
    for (PNode *p : f->fa_all_PNodes) {
      if (!p->live || !p->fa_live || !p->prim || p->prim->index != P_prim_period) continue;
      if (p->prim->raiser && f->calls.get(p)) continue;
      cchar *name = cg_selector_name(p);
      Sym *rt = p->rvals.n > 1 ? p->rvals[1]->type : nullptr;
      if (!name || !rt) continue;
      name = if1_cannonicalize_string(if1, name);
      Vec<Sym *> ms;
      if (rt->type_kind == Type_SUM)
        for (Sym *m : rt->has) ms.add(m);
      else
        ms.add(rt);
      for (Sym *m : ms) {
        if (!m || m->type_kind != Type_RECORD) continue;
        Sym *fam = cg_tag_family(m);
        Vec<cchar *> *v = cg_unset_checked.get(fam);
        if (!v || !v->set_in((char *)name)) continue;
        Vec<cchar *> *u = cg_unset_unchecked.get(fam);
        if (!u) cg_unset_unchecked.put(fam, (u = new Vec<cchar *>));
        u->set_add((char *)name);
      }
    }
}

static bool cg_type_has_nil(Sym *t) {
  if (!t) return false;
  if (t == sym_nil_type) return true;
  if (t->type_kind == Type_SUM)
    for (Sym *m : t->has)
      if (m == sym_nil_type) return true;
  return false;
}

// What one record type's field asks of the representation (the strongest
// wins across a family, cg_unset_family_repr): the bit when "unset" cannot
// live in the value; else the sentinel when None is a value; else NULL. A
// clone whose layout holds no such field (no type) asks nothing.
static int cg_unset_clone_need(Sym *t, int i) {
  Sym *ft = t->has[i]->type;
  if (!ft) return CG_UNSET_NONE;
  // The NULL and sentinel forms live in the field's value, so the store of
  // that value must be emitted (cg_field_live), and the field must hold a
  // pointer: typed, or a union of pointers (`_CG_any`; pyc boxes nothing,
  // so no scalar shares one). None is NULL, so a None-able field -- None
  // alone included -- needs the sentinel.
  if (!cg_field_live(t, i) || !cg_repr(ft).pointer_like()) return CG_UNSET_BIT;
  if (!cg_type_has_nil(ft)) return CG_UNSET_NULL;
  Vec<cchar *> *u = cg_unset_unchecked.get(cg_tag_family(t));
  if (u && u->set_in((char *)if1_cannonicalize_string(if1, t->has[i]->name))) return CG_UNSET_BIT;
  return CG_UNSET_SENTINEL;
}

// Clones of one class may share a class tag, and then nothing at run time
// tells them apart: a read through either tests the field as one of them
// says. So "unset" is represented the same way in every clone of the
// family -- per family and field name, the strongest any clone needs (the
// sentinel serves a never-None pointer as well as NULL does).
static Map<Sym *, Map<cchar *, int> *> cg_unset_family_reprs;
static Map<Sym *, int> cg_unset_family_bits;  // family -> 1 + has some bit field

static int cg_unset_rank(int r) { return r == CG_UNSET_BIT ? 3 : r == CG_UNSET_SENTINEL ? 2 : r == CG_UNSET_NULL ? 1 : 0; }

static void cg_unset_family_plan() {
  static bool done = false;
  if (done) return;
  done = true;
  for (Sym *t : if1->allsyms) {
    if (!t || t->type_kind != Type_RECORD) continue;
    Sym *fam = cg_tag_family(t);
    if (!cg_unset_checked.get(fam)) continue;
    Map<cchar *, int> *m = cg_unset_family_reprs.get(fam);
    if (!m) cg_unset_family_reprs.put(fam, (m = new Map<cchar *, int>));
    for (int i = 0; i < t->has.n; i++) {
      if (!cg_unset_field(t, i)) continue;
      cchar *nm = if1_cannonicalize_string(if1, t->has[i]->name);
      int need = cg_unset_clone_need(t, i), cur = m->get(nm);
      if (cg_unset_rank(need) > cg_unset_rank(cur)) m->put(nm, need);
    }
  }
  Vec<Sym *> fams;
  cg_unset_family_reprs.get_keys(fams);
  for (Sym *fam : fams) {
    Vec<int> reprs;
    cg_unset_family_reprs.get(fam)->get_values(reprs);
    bool bit = false;
    for (int r : reprs) bit = bit || r == CG_UNSET_BIT;
    cg_unset_family_bits.put(fam, bit ? 2 : 1);
  }
}

int cg_unset_repr(Sym *t, int i) {
  if (!cg_unset_field(t, i)) return CG_UNSET_NONE;
  cg_unset_family_plan();
  Map<cchar *, int> *m = cg_unset_family_reprs.get(cg_tag_family(t));
  int r = m ? m->get(if1_cannonicalize_string(if1, t->has[i]->name)) : 0;
  return r ? r : CG_UNSET_BIT;  // no clone gave the field a type: nothing reads a value
}

bool cg_unset_field(Sym *t, int i) {
  if (!t || t->type_kind != Type_RECORD || i < 0 || i >= t->has.n || !t->has[i] || !t->has[i]->name) return false;
  Vec<cchar *> *v = cg_unset_checked.get(cg_tag_family(t));
  return v && v->set_in((char *)if1_cannonicalize_string(if1, t->has[i]->name));
}

// Family-wide too, so the words sit at one offset in clones that share a tag
// (their layouts agree field for field; ifa/206 gives any that do not a tag
// of their own).
static int cg_layout_shared_words(Sym *t);
int cg_unset_words(Sym *t) {
  if (int w = cg_layout_shared_words(t)) return w;  // pyc issues/225
  if (!t || t->type_kind != Type_RECORD || !cg_unset_checked.get(cg_tag_family(t))) return 0;
  cg_unset_family_plan();
  return cg_unset_family_bits.get(cg_tag_family(t)) == 2 ? (t->has.n + 63) / 64 : 0;
}

void cg_unset_arms(PNode *n, cchar *field, Vec<Sym *> &classes, Vec<int> &index, bool *by_tag) {
  *by_tag = false;
  Sym *rt = n && n->rvals.n > 1 ? n->rvals[1]->type : nullptr;
  if (!rt || !field) return;
  Vec<Sym *> ms;
  if (rt->type_kind == Type_SUM)
    for (Sym *m : rt->has) ms.add(m);
  else
    ms.add(rt);
  int others = 0;
  for (Sym *m : ms) {
    // A None receiver is refused before the read (the None check codegen
    // emits for a None-able receiver), so it needs no tag test here.
    if (m == sym_nil_type) continue;
    int fi = -1;
    if (m && m->type_kind == Type_RECORD)
      for (int i = 0; i < m->has.n && fi < 0; i++)  // the first, as the read and the store take
        if (m->has[i] && m->has[i]->name == field) fi = i;
    if (fi >= 0 && cg_unset_field(m, fi)) {
      // Clones sharing a tag are one test (cg_unset_family_plan made their
      // representations agree).
      bool dup = false;
      for (int k = 0; k < classes.n; k++)
        if (index[k] == fi && !strcmp(cg_tag_name(classes[k]), cg_tag_name(m))) dup = true;
      if (!dup) {
        classes.add(m);
        index.add(fi);
      }
    } else
      others++;
  }
  *by_tag = others > 0 || classes.n > 1;
}

bool cg_has_attr_plan(PNode *n, Vec<Sym *> &types, Vec<int> &answer, Vec<int> &index, bool *nil, bool *by_tag,
                      cchar **why) {
  *nil = *by_tag = false;
  *why = nullptr;
  Sym *rt = n->rvals.n > 3 ? n->rvals[2]->type : nullptr;
  cchar *name = cg_selector_name(n);
  if (!rt || !name) {
    *why = "the receiver has no type";
    return false;
  }
  name = if1_cannonicalize_string(if1, name);
  Vec<Sym *> ms;
  if (rt->type_kind == Type_SUM)
    for (Sym *m : rt->has) ms.add(m);
  else
    ms.add(rt);
  for (Sym *m : ms) {
    if (m == sym_nil_type) {
      *nil = true;
      continue;
    }
    int fi, a = cg_has_attr_answer(m, name, &fi);
    // Clones that share a tag are one arm (their answers must agree).
    bool dup = false;
    for (int k = 0; k < types.n; k++)
      if (cg_has_classtag(types[k]) && cg_has_classtag(m) && !strcmp(cg_tag_name(types[k]), cg_tag_name(m))) {
        if (answer[k] != a || index[k] != fi) {
          *why = "two clones of one class answer differently and share a class tag";
          return false;
        }
        dup = true;
      }
    if (dup) continue;
    types.add(m), answer.add(a), index.add(fi);
  }
  for (int k = 1; k < types.n; k++)
    if (answer[k] != answer[0] || answer[k] == CG_HAS_TEST) *by_tag = true;
  if (*by_tag)
    for (Sym *m : types)
      if (!cg_has_classtag(m)) {
        *why = "the receiver's types answer differently and one of them has no class tag";
        return false;
      }
  return true;
}

cchar *cg_unset_message(Sym *t, cchar *field) {
  Sym *fam = cg_tag_family(t);
  char buf[512];
  snprintf(buf, sizeof(buf), "'%s' object has no attribute '%s'", fam && fam->name ? fam->name : "object",
           field ? field : "?");
  return dupstr(buf);
}

PNode *cg_raiser_exc_reload(PNode *prim) {
  if (!prim || !prim->prim || !prim->prim->raiser || prim->cfg_succ.n != 1) return nullptr;
  PNode *m = prim->cfg_succ[0];
  if (!m || !m->code || m->code->kind != Code_MOVE || !m->live || !m->fa_live) return nullptr;
  if (m->cfg_pred.n != 1 || m->cfg_succ.n != 1 || m->lvals.n != 1 || m->rvals.n != 1) return nullptr;
  Var *t = m->lvals[0];
  if (!t || t->uses.n != 1) return nullptr;
  PNode *is = m->cfg_succ[0];
  if (!is || t->uses[0] != is || !is->prim || is->prim->index != P_prim_isinstance) return nullptr;
  if (is->rvals.n < 4 || is->rvals[2] != t || !is->lvals.n) return nullptr;
  Sym *cls = is->rvals[3]->sym;
  if (!cls || !(cls == sym_nil_type || cls->meta_type == sym_nil_type)) return nullptr;
  if (is->cfg_succ.n != 1) return nullptr;
  PNode *iff = is->cfg_succ[0];
  if (!iff || !iff->code || iff->code->kind != Code_IF || !iff->code->exc_check || !iff->rvals.n ||
      iff->rvals[0] != is->lvals[0])
    return nullptr;
  return m;
}

PNode *cg_raiser_exc_check_if(FA *fa, PNode *prim) {
  PNode *m = cg_raiser_exc_reload(prim);
  if (!m || !cg_get_string(m->lvals[0])) return nullptr;
  PNode *iff = m->cfg_succ[0]->cfg_succ[0];
  if (!iff->live || !iff->fa_live || iff->cfg_succ.n != 2 || cg_const_if_successor(fa, iff) >= 0) return nullptr;
  if (!iff->cfg_succ[0] || !iff->cfg_succ[0]->fa_live || !iff->cfg_succ[1] || !iff->cfg_succ[1]->fa_live) return nullptr;
  if (!iff->code->label[1]) return nullptr;
  return iff;
}

bool cg_fun_has_exc_check(Fun *f) {
  static Map<Fun *, int> memo;
  if (int r = memo.get(f)) return r == 2;
  bool has = false;
  for (PNode *p : f->fa_all_PNodes)
    if (p && p->live && p->fa_live && p->code && p->code->kind == Code_IF && p->code->exc_check) {
      has = true;
      break;
    }
  memo.put(f, has ? 2 : 1);
  return has;
}

bool virtual_cg_is_const_folded_send(PNode *pn) {
  if (!pn || !pn->code || pn->code->kind != Code_SEND) return false;
  if (!pn->prim || (pn->prim->nonfunctional && pn->prim->index != P_prim_await)) return false;
  // issues/218: a checked index can raise; knowing the element it would
  // read (a one-element literal, `[1][i]`) does not make the check moot.
  if (pn->prim->raiser) return false;
  // A registered primitive with an effect (`print` through
  // P_prim_primitive) runs even when its result is known: the inliner can
  // put one where a call's constant result is (a function `{ print(x); 7 }`
  // whose reply is dead because its value is the constant 7), and folding
  // it dropped the print.
  if (pn->prim->index == P_prim_primitive && !is_functional(if1, pn->code)) return false;
  if (pn->lvals.n != 1) return false;
  Var *lv = pn->lvals.v[0];
  if (!lv) return false;
  if (pn->prim->index == P_prim_await) {
    // issues/022: `await`'s RESULT can be a provable compile-time
    // constant (FA constant-propagates through the awaited function's
    // body) even when the OPERAND is a genuine, dynamically
    // constructed coroutine whose body still has to actually run --
    // suspending/resuming it isn't optional just because its return
    // value is known ahead of time. Checking the operand's OWN
    // constant-ness doesn't distinguish the two cases (FA's abstract
    // value for a real async call's result is exactly as constant as
    // a literal's -- that's the whole reason the result folds at
    // all); have to look at *how* the operand was produced instead:
    // if it's the result of a real call (Code_SEND with no prim --
    // `emit_send_call`'s case, per virtual_cg_emit_send below), it's
    // a genuine coroutine construction and must not be skipped. Only
    // a non-call operand (e.g. `await 42`, a literal -- not really
    // awaitable in real Python either, `co_await`ing one wouldn't
    // even compile; this is the sole reason P_prim_await is exempted
    // from the `nonfunctional` early-out above at all) is safe to
    // fold away. This check only sees the real call's Var (with a
    // proper `.def`) rather than a disconnected constant stand-in
    // because ifa/optimize/inline.cc's sub_constants leaves an
    // await's own operand alone -- and ifa/optimize/dead.cc's
    // mark_live_avars keeps it genuinely live even though it's
    // constant -- both carrying the identical exemption rationale.
    int o = (pn->rvals.n && pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
    if (o >= pn->rvals.n) return false;
    Var *operand = pn->rvals.v[o];
    if (operand && operand->def && operand->def->code && operand->def->code->kind == Code_SEND &&
        !operand->def->prim)
      return false;
  }
  return get_constant(lv) != nullptr;
}

void virtual_cg_emit_send(VirtualCGEmitter *emitter, PNode *pn) {
  if (!pn) return;
  // ifa/issues/184: before the constant-fold early-out -- a read whose
  // value is a known constant still raises when its receiver is None.
  cchar *nil_sel = nullptr;
  if (Var *recv = nil_period_receiver(pn, &nil_sel)) {
    emitter->emit_none_check(recv, nil_sel);
    if (pn->prim->index == P_prim_setter && recv->type == sym_nil_type) return;  // always None: no store
  }
  if (virtual_cg_is_const_folded_send(pn)) return;
  if (pn->prim) {
    int idx = pn->prim->index;
    if (idx == P_prim_reply) return;
    if (emitter->emit_send_any_prim(pn)) return;
    if (emitter->emit_send_unaryop(pn)) return;
    if (emitter->emit_send_binop(pn)) return;
    if (emitter->emit_send_period(pn)) return;
    if (emitter->emit_send_setter(pn)) return;
    if (emitter->emit_send_new(pn)) return;
    if (emitter->emit_send_clone(pn)) return;
    if (emitter->emit_send_len(pn)) return;
    if (emitter->emit_send_strcat(pn)) return;
    if (emitter->emit_send_is(pn)) return;
    if (emitter->emit_send_coerce(pn)) return;
    if (emitter->emit_send_make(pn)) return;
    if (emitter->emit_send_index_load(pn)) return;
    if (emitter->emit_send_index_store(pn)) return;
    if (emitter->emit_send_sizeof(pn)) return;
    if (emitter->emit_send_primitive(pn)) return;
    if (emitter->emit_send_typeof(pn)) return;
    if (emitter->emit_send_default_prim(pn)) return;
    // ifa/issues/181: no emitter claimed this prim. It must not silently
    // produce no code -- a live result then reads as zero, which is how
    // `**` printed 0 on the LLVM backend (ifa/180). The backend may handle
    // it deliberately; otherwise this is a compile error. IFA_DBG_NOEMIT
    // lists every prim that reaches here.
    if (getenv("IFA_DBG_NOEMIT"))
      fprintf(stderr, "NOEMIT prim=%s lvals=%d live=%d at %s:%d\n", pn->prim->name, pn->lvals.n,
              pn->lvals.n && pn->lvals.v[0] ? (int)pn->lvals.v[0]->live : -1,
              pn->code ? pn->code->pathname() : "?",
              pn->code ? pn->code->line() : -1);
    if (emitter->emit_send_unhandled(pn)) return;
    fail("codegen: no code generated for primitive '%s' at %s:%d (ifa/issues/181)", pn->prim->name,
         pn->code ? pn->code->pathname() : "?", pn->code ? pn->code->line() : -1);
    return;
  }
  emitter->emit_send_call(pn);
}

// ifa/issues/123: run AFTER emission -- cg_slot_use_* is populated by the
// emitters, so reporting from inside cg_build_new_to_val_map (which runs
// BEFORE them) saw an empty set and called every slot unused.
void cg_report_slot_use(FA *fa) {
  // ifa/issues/123: WHICH method slots are actually needed?
  //
  // A member only has to occupy a slot if something dispatches through
  // it. Two facts here already decide that: `poly_names` is every method
  // name appearing at a POLYMORPHIC call site (fns->n > 1) anywhere, and
  // `cg_new_to_val_map` is every (creator, slot) the registry will
  // actually store into. A member that is in neither is reached only by
  // direct calls, and its slot is pure overhead -- 8 bytes per instance.
  //
  // Report-only. Eliminating them is NOT simply cg_field_live returning
  // 0: dropping a member changes the BYTE offsets of the members after
  // it (the `eN` suffix keeps the has-index, so the numbering does not
  // shift, but the C struct layout does), so two classes reached through
  // one union receiver must agree on the live SET -- the ifa/122 layout
  // contract. Elimination therefore has to be decided per prefix GROUP,
  // not per class.
  if (!getenv("IFA_DBG_SLOTUSE")) return;
  {
    Vec<int> stored_slots;  // flattened, per creator -- membership test only
    for (int i = 0; i < cg_new_to_val_map.n; i++)
      if (cg_new_to_val_map.v[i].key && cg_new_to_val_map.v[i].value)
        for (PolymorphicSlot &ps : *cg_new_to_val_map.v[i].value) stored_slots.set_add(ps.slot);
    // A member is only a METHOD slot if some function in the program
    // bears that name. Without this filter every DATA field counts as
    // "never dispatched" too -- mass/pos are not in poly_names and are
    // not stored by the registry either -- which overstated the figure
    // badly (bh read 65% before this line existed).
    Vec<cchar *> method_names;
    for (Fun *f : fa->funs)
      if (f && f->sym && f->sym->name) method_names.set_add(f->sym->name);
    // THE READ SIDE. A slot is also used when the member is read as an
    // ATTRIBUTE -- `f = obj.method`, or any attribute access whose
    // selector names a method -- which goes through cg.cc's generic
    // P_prim_period getter and never appears in `poly_names` (built from
    // polymorphic CALL sites) nor in the store registry. Eliminating a
    // slot that is only read this way turns the access into the
    // getter's "not a field" refusal.
    // Tracked PER CLASS, not per name: a name-global set says `foo` read
    // on ANY class marks `foo` used on EVERY class, which is far too
    // coarse to decide elimination.
    Vec<Sym *> read_cls;
    Vec<cchar *> read_nm;
    Vec<cchar *> read_names;  // the coarse set, kept only to contrast
    for (Fun *f : fa->funs)
      for (PNode *n : f->fa_all_PNodes) {
        if (!n || !n->prim || n->prim->index != P_prim_period) continue;
        if (n->rvals.n < 4 || !n->rvals[3]->sym || !n->rvals[3]->sym->is_symbol || !n->rvals[3]->sym->name) continue;
        cchar *nm = n->rvals[3]->sym->name;
        read_names.set_add(nm);
        for (EntrySet *es : f->ess) {
          if (!es) continue;
          AVar *obj = make_AVar(n->rvals[1], es);
          if (!obj || !obj->out) continue;
          for (CreationSet *rcs : *obj->out) if (rcs && rcs->type) { read_cls.add(rcs->type); read_nm.add(nm); }
        }
      }
    auto read_on = [&](Sym *cls, cchar *nm) {
      for (int k = 0; k < read_cls.n; k++)
        if (read_cls.v[k] == cls && read_nm.v[k] && !strcmp(read_nm.v[k], nm)) return true;
      return false;
    };
    long members = 0, dead = 0, dead_bytes = 0, methods = 0, coarse_only = 0, name_only = 0, unemitted = 0, unread = 0;
    Vec<Sym *> seen;
    for (CreationSet *cs : fa->css) {
      if (!cs || !cs->type || !seen.set_add(cs->type)) continue;
      Sym *t = cs->type;
      long cdead = 0;
      for (int i = 0; i < t->has.n; i++) {
        Sym *m = t->has[i];
        if (!m || !m->name || !cg_field_live(t, i)) continue;
        members++;
        if (!method_names.set_in(m->name)) continue;  // data field, not a slot
        methods++;
        bool is_poly = poly_names.set_in(m->name) != 0;
        bool is_stored = stored_slots.set_in(i) != 0;
        // Emission truth, not names: was an access to THIS slot of THIS
        // class actually emitted anywhere?
        bool emitted = false, emitted_read = false;
        for (int k = 0; k < cg_slot_use_cls.n; k++)
          if (cg_slot_use_cls.v[k] == t && cg_slot_use_idx.v[k] == i) {
            emitted = true;
            emitted_read = cg_slot_use_rd.v[k] != 0;
            break;
          }
        if (!emitted_read) unread++;
        bool is_read = read_on(t, m->name);
        if (is_read && !emitted) name_only++;
        if (read_names.set_in(m->name) && !is_read) coarse_only++;
        if (!emitted) unemitted++;
        if (!is_poly && !is_stored && !is_read) { dead++; cdead++; dead_bytes += 8; }
      }
      if (cdead && t->name)
        fprintf(stderr, "[slotuse] %-24s live=%d never-dispatched=%ld\n", t->name, t->has.n, cdead);
    }
    fprintf(stderr,
            "[slotuse] TOTAL live members=%ld of which method slots=%ld; never-dispatched=%ld "
            "(%ld%% of slots, %ld%% of members) ~%ld bytes\n",
            members, methods, dead, methods ? 100 * dead / methods : 0, members ? 100 * dead / members : 0,
            dead_bytes);
    fprintf(stderr, "[slotuse] (name-global read set would have spared %ld more)\n", coarse_only);
    fprintf(stderr, "[slotuse] BY EMISSION: method slots with no emitted access = %ld of %ld (%ld%%); "
                    "name-matching alone would have kept %ld of those alive\n",
            unemitted, methods, methods ? 100 * unemitted / methods : 0, name_only);
    // Name the slots that ARE read: with a precise call graph these
    // should be only the genuinely polymorphic dispatches.
    for (int k = 0; k < cg_slot_use_cls.n; k++)
      if (cg_slot_use_rd.v[k]) {
        Sym *t = cg_slot_use_cls.v[k];
        int i = cg_slot_use_idx.v[k];
        cchar *nm = (t && i >= 0 && i < t->has.n && t->has[i] && t->has[i]->name) ? t->has[i]->name : "?";
        if (!method_names.set_in(nm)) continue;  // data field read, not a slot
        fprintf(stderr, "[slotuse] READ-METHOD %s.e%d /* %s */\n", t && t->name ? t->name : "?", i, nm);
      }
    fprintf(stderr, "[slotuse] NEVER READ (only written, or untouched) = %ld of %ld method slots (%ld%%)\n",
            unread, methods, methods ? 100 * unread / methods : 0);
  }
}

// -------------------------------------------------------------
// ifa/issues/122 Phase 0 -- the blind-cast layout contract
//
// Field access in the emitted C is by member NAME (`->eN` at the `has`
// index), so a correctly typed access does not care about offsets. But a
// method shared between a base and its subclasses is emitted ONCE, takes
// a generic receiver and blind-casts it to one class's layout -- and C
// computes the offset from the CAST-TO struct. That is sound only while
// the two layouts agree on everything up to the accessed slot.
//
// Nothing stated that rule and nothing checked it. It held by the
// accident of dense layout (every class emits a member per has-index),
// which is why ifa/110 was able to append an override slot and shift
// every later field, and why ifa/121's per-class field elision printed
// wrong answers instead of failing to build.
//
// The check is deliberately SYNTACTIC: agreement on the emitted
// `(index -> C type)` prefix, plus the classtag header, is sufficient
// for offset agreement and needs no size model. Recorded BY the
// emitters, so it cannot drift from the casts they actually write.
// -------------------------------------------------------------

static Vec<Sym *> cg_bc_to, cg_bc_actual;
static Vec<int> cg_bc_slot;
// ifa/206: parallel to the above. `field` marks a field access (the slot's
// bits are read as cast_to's member), and `fun` the function whose formal
// the accessed object is, when it is one.
static Vec<int> cg_bc_field;
static Vec<Fun *> cg_bc_fun;
static Vec<Fun *> cg_bc_where;  // the function of the first access recorded, for the message
static Vec<int> cg_bc_formal;     // with `fun`: which formal (call-site position) the object is
// An obligation is a function of (cast_to, actual, slot, field, fun, formal) alone,
// so each is recorded once. othello3 emits a cast per member of an
// 830-class union at thousands of sites, and recording every one ran the
// heap out (ifa/186).
static std::set<std::tuple<int, int, int, int, int, int>> cg_bc_seen;

static void cg_note_obligation(Sym *cast_to, Sym *actual, int slot, int field, Fun *fun, Fun *where = nullptr,
                               int formal = 0) {
  if (!cast_to || !actual || slot < 0) return;
  if (cast_to == actual && !fun) return;
  if (!cg_bc_seen.insert({cast_to->id, actual->id, slot, field, fun ? fun->id : -1, formal}).second) return;
  cg_bc_formal.add(formal);
  cg_bc_to.add(cast_to);
  cg_bc_actual.add(actual);
  cg_bc_slot.add(slot);
  cg_bc_field.add(field);
  cg_bc_fun.add(fun);
  cg_bc_where.add(where ? where : fun);
}

void cg_note_blind_cast_1(Sym *cast_to, Sym *actual, int slot) {
  if (cast_to == actual) return;
  cg_note_obligation(cast_to, actual, slot, 0, nullptr);
}

// The members of `actual` a cast to `cast_to` at `slot` has to be sound
// for: the type itself, or a union's members that HAVE the field being
// read. A member that does not even have the field is not one of them --
// webserver reaches a `{str, dict}` receiver where `resolve_union_receiver`
// picks `dict`, and `str` has no such field, so the access never happens on
// a `str` (and would be a type violation reported elsewhere if it did).
// Without this filter that program alone reported 23 false violations.
static void cg_cast_members(Sym *cast_to, Sym *actual, int slot, Vec<Sym *> &out) {
  if (actual->type_kind != Type_SUM) {
    out.add(actual);
    return;
  }
  cchar *fname = (slot >= 0 && slot < cast_to->has.n && cast_to->has[slot]) ? cast_to->has[slot]->name : nullptr;
  for (Sym *m : actual->has) {
    if (!m || m == sym_nil_type) continue;
    if (fname) {
      bool has_it = false;
      for (Sym *f : m->has)
        if (f && f->name == fname) { has_it = true; break; }
      if (!has_it) continue;
    }
    out.add(m);
  }
}

// `actual` is often a union: the cast has to be sound for every member
// the receiver can ACTUALLY hold at this access (cg_cast_members).
//
// What it records is a function of (cast_to, actual, slot), so a triple is
// expanded once. A slot call on othello3's 894-class union notes the whole
// union once per class at every `.go()` site, and each note walked the 894
// members' fields: 40 s of writing the C.
void cg_note_blind_cast(Sym *cast_to, Sym *actual, int slot) {
  if (!actual || !cast_to) return;
  static std::set<std::tuple<int, int, int>> expanded;
  if (!expanded.insert({cast_to->id, actual->id, slot}).second) return;
  Vec<Sym *> members;
  cg_cast_members(cast_to, actual, slot, members);
  for (Sym *m : members) cg_note_blind_cast_1(cast_to, m, slot);
}

// The cast in a class-tag ARM: the arm runs only on objects whose tag is
// `cast_to`'s family, so of a union receiver it is sound for exactly the
// members of that family. Asking for every member that has the field
// (cg_cast_members) reported a subclass's arm against its base class once a
// receiver held both (pathlib's `{PurePath, MyPath}` under the stage-0
// hoist, issues/225): a read the tag test already excludes.
void cg_note_arm_cast(Sym *cast_to, Sym *actual, int slot) {
  if (!actual || !cast_to) return;
  if (actual->type_kind != Type_SUM) {
    cg_note_blind_cast(cast_to, actual, slot);
    return;
  }
  Sym *fam = cg_tag_family(cast_to);
  for (Sym *m : actual->has)
    if (m && m != sym_nil_type && cg_tag_family(m) == fam) cg_note_blind_cast_1(cast_to, m, slot);
}

// ifa/206: is `v` the Var `target` (a formal), or a copy of it through SSU
// moves? Compared by identity: a clone's formal Vars are its `args`
// entries, which do not all carry is_formal.
static bool cg_is_copy_of(Var *v, Var *target) {
  for (int k = 0; v && k < 1000; k++) {
    if (v == target) return true;
    PNode *d = v->def;
    if (!d || !d->code || d->code->kind != Code_MOVE || d->rvals.n != 1 || d->lvals.n != 1 || d->lvals[0] != v)
      return false;
    v = d->rvals[0];
  }
  return false;
}

// ifa/206: the call-site position (1-based, as Position2int numbers it)
// of the formal of `f` that `v` is a copy of, or 0.
static int cg_formal_pos(Fun *f, Var *v) {
  for (int i = 0; i < f->args.n; i++) {
    MPosition *cp = f->args.v[i].key;
    Var *fv = f->args.v[i].value;
    if (!cp || !fv || cp->pos.n != 1) continue;
    if (cg_is_copy_of(v, fv)) return (int)Position2int(cp->pos[0]);
  }
  return 0;
}

void cg_note_field_access(Fun *f, Var *recv, Sym *cast_to, int slot) {
  if (!recv || !recv->type || !cast_to) return;
  int pos = f ? cg_formal_pos(f, recv) : 0;
  // Recorded UNEXPANDED when the object is a formal: which members reach
  // it is only known once every call site has been emitted.
  if (pos) {
    cg_note_obligation(cast_to, recv->type, slot, 1, f, f, pos);
    return;
  }
  Vec<Sym *> members;
  cg_cast_members(cast_to, recv->type, slot, members);
  for (Sym *m : members) cg_note_obligation(cast_to, m, slot, 1, nullptr, f);
}

// ifa/206: dispatch sites emitted as tag/slot dispatch, with the candidates
// each one calls DIRECTLY.
static Map<PNode *, Vec<Fun *> *> cg_dispatch_sites;

void cg_note_dispatch_site(PNode *pn, Vec<Fun *> &direct) {
  Vec<Fun *> *d = cg_dispatch_sites.get(pn);
  if (!d) {
    d = new Vec<Fun *>();
    cg_dispatch_sites.put(pn, d);
  }
  for (Fun *f : direct)
    if (f) d->set_add(f);
}

// ifa/206: the types that can reach formal `pos` of `f`. Every call edge
// into `f` (Fun::calls) passes the operand at that position to the formal,
// so its type is a superset of what arrives -- except the receiver at a
// site emitted as slot dispatch (cg_note_dispatch_site) that does not call
// `f` directly: there the object's own method slot chose `f`, so its class
// is one whose constructor stored `f` (cg_new_to_val_map's registrations).
// Unknown, and the formal's whole type used, when `f` escapes as a value (a
// prototype store is what an unregistered constructor's objects inherit,
// and an indirect call passes anything), when an edge has no operand at the
// position, or when no edge reaches the formal at all.
typedef std::pair<Fun *, int> CgFormal;
static std::map<CgFormal, Vec<Sym *> *> cg_reach;
static std::set<CgFormal> cg_reach_unknown;
static Map<Fun *, cchar *> cg_reach_escaped;
static bool cg_reach_built = false;

static bool cg_reach_add(CgFormal k, Sym *t) {
  if (!t) return false;
  Vec<Sym *> *&r = cg_reach[k];
  if (!r) r = new Vec<Sym *>();
  bool grew = false;
  if (t->type_kind == Type_SUM) {
    for (Sym *m : t->has)
      if (m && r->set_add(m)) grew = true;
  } else if (r->set_add(t))
    grew = true;
  return grew;
}

// A formal passed straight on to a callee's formal contributes what reaches
// IT, not its whole type: lerp(self, ..) calls `dest.sub(self)`, and what
// reaches sub's `r` there is what reaches lerp's `self`. So the edges are
// solved as a fixpoint, with unknown propagating along them.
static void cg_build_reach() {
  cg_reach_built = true;
  if (!cg_slot_fa) return;
  std::map<CgFormal, std::vector<CgFormal>> succ;  // (caller formal) -> (callee formals it is passed to)
  std::set<CgFormal> reached;                       // has a registration or an edge
  for (int i = 0; i < cg_new_to_val_map.n; i++) {
    if (!cg_new_to_val_map.v[i].key || !cg_new_to_val_map.v[i].value) continue;
    for (PolymorphicSlot &ps : *cg_new_to_val_map.v[i].value) {
      int sp = cg_slot_self_rval.get(ps.fun_val);
      if (!sp || !ps.classes) continue;
      reached.insert({ps.fun_val, sp});
      for (Sym *c : *ps.classes) cg_reach_add({ps.fun_val, sp}, c);
    }
  }
  for (Fun *g : cg_slot_fa->funs) {
    if (!g || !g->live) continue;
    for (int ci = 0; ci < g->calls.n; ci++) {
      PNode *pn = g->calls[ci].key;
      Vec<Fun *> *fns = g->calls[ci].value;
      if (!pn || !fns) continue;
      Vec<Fun *> *direct = cg_dispatch_sites.get(pn);
      for (Fun *t : *fns) {
        if (!t) continue;
        int self_pos = (direct && !direct->set_in(t)) ? cg_slot_self_rval.get(t) : 0;
        for (int ai = 0; ai < t->args.n; ai++) {
          MPosition *cp = t->args.v[ai].key;
          if (!cp || !t->args.v[ai].value || cp->pos.n != 1) continue;
          int p = (int)Position2int(cp->pos[0]);
          if (p == self_pos) continue;  // the slot decided: registrations
          CgFormal k{t, p};
          reached.insert(k);
          Var *rv = (p >= 1 && p <= pn->rvals.n) ? pn->rvals[p - 1] : nullptr;
          if (!rv || !rv->type) {
            cg_reach_unknown.insert(k);
            continue;
          }
          if (int q = cg_formal_pos(g, rv))
            succ[{g, q}].push_back(k);
          else
            cg_reach_add(k, rv->type);
        }
      }
    }
    for (PNode *n : g->fa_all_PNodes) {
      if (!n || !n->code) continue;
      int first = n->code->kind == Code_SEND ? 1 : 0;  // a SEND's rvals[0] is its callee
      for (int i = first; i < n->rvals.n; i++) {
        Var *v = n->rvals[i];
        if (v && v->sym && v->sym->is_fun && v->sym->fun) cg_reach_escaped.put(v->sym->fun, "used as a value");
      }
    }
  }
  // Unknown: explicit, an escaped function's formals, and a formal nothing
  // reaches; then everything they are passed on to.
  std::vector<CgFormal> work;
  for (auto &e : succ)
    if (cg_reach_escaped.get(e.first.first) || !reached.count(e.first)) cg_reach_unknown.insert(e.first);
  for (const CgFormal &k : cg_reach_unknown) work.push_back(k);
  while (!work.empty()) {
    CgFormal k = work.back();
    work.pop_back();
    auto it = succ.find(k);
    if (it == succ.end()) continue;
    for (const CgFormal &d : it->second)
      if (cg_reach_unknown.insert(d).second) work.push_back(d);
  }
  // Then the known sets, to a fixpoint (they only grow; the lattice is finite).
  for (auto &e : succ) work.push_back(e.first);
  while (!work.empty()) {
    CgFormal k = work.back();
    work.pop_back();
    if (cg_reach_unknown.count(k)) continue;
    auto rk = cg_reach.find(k);
    if (rk == cg_reach.end() || !rk->second) continue;
    for (const CgFormal &d : succ[k]) {
      if (cg_reach_unknown.count(d)) continue;
      bool grew = false;
      for (Sym *c : *rk->second)
        if (c && cg_reach_add(d, c)) grew = true;
      if (grew && succ.count(d)) work.push_back(d);
    }
  }
}

static cchar *cg_reaching_types(Fun *f, int pos, Vec<Sym *> *&out) {
  if (!cg_reach_built) cg_build_reach();
  if (cchar *w = cg_reach_escaped.get(f)) return w;
  if (cg_reach_unknown.count({f, pos})) return "a call passes no operand at its position";
  auto it = cg_reach.find({f, pos});
  if (it == cg_reach.end()) return "no call edge reaches it";
  out = it->second;
  return nullptr;
}

// pyc issues/225: SHARED-OFFSET LAYOUT. A field read or written through a
// receiver that holds several classes (a hoisted contour: one
// `Filterer.__init__` for every Filterer subclass) is one access, so the
// field must sit at one offset in each of them. Member indices are per class
// (`filters` is e52 in RootLogger and e46 in StreamHandler), and so are the
// members before it, so has-index order does not give that.
//
// cg_plan_shared_layout groups the (class, member) pairs such accesses join.
// A class in a connected set of such classes is laid out as
//
//   [tag, its members in has order, a moved one leaving a HOLE of its type]
//   padded to K, one size for the whole set           (the TAIL entry)
//   [one entry per group, in one order: its member, or a PAD of the type]
//   [set words, one count for the set]
//
// The prefix is unchanged but for holes of the same width, so every blind
// cast that relied on two classes agreeing up to a slot still does; the
// groups sit at offset K in every class of the set. A class no such access
// touches keeps the plain has order. Both backends emit from this plan;
// access stays by has-index (C names eN; LLVM maps it with llvm_fld).
enum { CGL_MEMBER, CGL_HOLE, CGL_TAIL, CGL_GPAD };
struct CGLEntry {
  int kind, idx;  // idx: has-index for MEMBER/HOLE, group for GPAD
  Sym *type;      // the member Sym whose type a HOLE/GPAD takes
};
static std::map<Sym *, std::vector<CGLEntry>> cg_layout_plan;
static std::map<Sym *, std::vector<int>> cg_layout_posv;  // has-index -> entry
static std::map<Sym *, int> cg_layout_K;                  // the TAIL's end, bytes
static std::map<Sym *, int> cg_layout_bitbase;            // shared fields' first set bit
static Map<Sym *, int> cg_layout_words;                   // set words, shared count

static int cg_layout_shared_words(Sym *t) { return t ? cg_layout_words.get(t) : 0; }
bool cg_layout_words_first(Sym *t) { return false; }  // the words stay last
bool cg_layout_planned(Sym *s) { return s && cg_layout_plan.count(s); }

int cg_layout_n(Sym *s) {
  auto it = s ? cg_layout_plan.find(s) : cg_layout_plan.end();
  return it != cg_layout_plan.end() ? (int)it->second.size() : (s ? s->has.n : 0);
}

int cg_layout_entry(Sym *s, int k, Sym **pad) {
  *pad = nullptr;
  auto it = cg_layout_plan.find(s);
  if (it == cg_layout_plan.end()) return k;
  CGLEntry &e = it->second[(size_t)k];
  if (e.kind == CGL_MEMBER) return e.idx;
  if (e.kind == CGL_TAIL) return -2;
  *pad = e.type;
  return -1;
}

int cg_layout_tail_bytes(Sym *s) {
  auto it = cg_layout_K.find(s);
  return it == cg_layout_K.end() ? 0 : it->second;
}

int cg_layout_pos(Sym *s, int i) {
  auto it = s ? cg_layout_posv.find(s) : cg_layout_posv.end();
  if (it == cg_layout_posv.end()) return i;
  if (i >= s->has.n) return cg_layout_n(s) + (i - s->has.n);  // the set words, after every entry
  return it->second[(size_t)i];
}

static bool cg_layout_shared_loc(Sym *s, int i, int *rel);
// A prefix member keeps its has-index (holes hold the numbering); a shared
// field's bit is the set's base plus its place in the region, one bit for
// every class of the set.
int cg_unset_bit(Sym *t, int i) {
  int rel;
  if (!cg_layout_planned(t) || i < 0 || i >= t->has.n || !cg_layout_shared_loc(t, i, &rel)) return i;
  return cg_layout_bitbase[t] + rel;
}

// Width of entry `k` of `s`'s layout. A TAIL counts as K, so two TAILs agree
// exactly when the prefix regions end at the same offset.
static int cg_entry_width(Sym *s, int k, CGRepr *r = nullptr) {
  if (k < 0 || k >= cg_layout_n(s)) return -2;
  Sym *pad;
  int i = cg_layout_entry(s, k, &pad);
  if (i >= 0) return cg_member_width(s, i, r);
  if (i == -2) return cg_layout_tail_bytes(s);
  CGRepr m = cg_repr(pad->type);
  if (r) *r = m;
  return m.width;
}

// Where `s`'s member `i` lives: in the shared region (true; `*rel` counts
// entries after the TAIL) or in the prefix (false; `*rel` is its entry).
static int cg_layout_tail_pos(Sym *s) {
  auto it = cg_layout_plan.find(s);
  if (it == cg_layout_plan.end()) return -1;
  for (size_t k = 0; k < it->second.size(); k++)
    if (it->second[k].kind == CGL_TAIL) return (int)k;
  return -1;
}

static bool cg_layout_shared_loc(Sym *s, int i, int *rel) {
  int p = cg_layout_pos(s, i), t = cg_layout_tail_pos(s);
  if (t >= 0 && p > t) {
    *rel = p - t;
    return true;
  }
  *rel = p;
  return false;
}

// The entry of `b` at the place `a`'s member `slot` occupies, or -1.
static int cg_layout_peer_entry(Sym *a, Sym *b, int slot) {
  int rel;
  if (!cg_layout_shared_loc(a, slot, &rel)) return rel;
  int tb = cg_layout_tail_pos(b);
  if (tb < 0 || cg_layout_tail_bytes(a) != cg_layout_tail_bytes(b)) return -1;
  return tb + rel;
}

// The C type of `s`'s emitted member `i` -- exactly what the struct
// emitter writes. nullptr means the member is not emitted at all.
cchar *cg_member_ctype(Sym *s, int i) {
  if (!s || i < 0 || i >= s->has.n || !s->has[i]) return nullptr;
  if (!s->has[i]->type) return "<placeholder>";  // char eN[0], zero width
  return c_type(s->has[i]);
}

// Offsets depend on a member's WIDTH, not on its typedef's spelling.
// `plane.e12` is `_CG_pf60` and `sphere.e12` is `_CG_pf64` -- two
// function-pointer typedefs; `_CG_float64` and `_CG_ps15822` are a
// double and a pointer. All four are 8 bytes, so everything after them
// sits at the same offset and none of it is a layout problem. Comparing
// spellings reported 81 false violations on pygmy alone. The widths come
// from the representation oracle (ifa/201), which knows every type's.
//
// ifa/206: at the slot a field access reads or writes, the bits are
// interpreted as `a`'s member, so equal width is not enough: an int64 read
// as a float64 is the same 8 bytes and the wrong number.

// Why reading `b` through `a`'s layout at `slot` is unsound, or nullptr if
// it is sound; `*at` is the first disagreeing member.
cchar *cg_layout_mismatch(Sym *a, Sym *b, int slot, int *at) {
  *at = -1;
  if (cg_has_classtag(a) != cg_has_classtag(b)) return "classtag header present in one and not the other";
  if (slot < 0 || slot >= a->has.n) {
    *at = slot;
    return "member absent";
  }
  // Compared entry by entry in EMITTED order (cg_plan_shared_layout), up to
  // and including the entry holding `a`'s member `slot`. `*at` names `a`'s
  // has-index there (or `slot` for a pad). A member in the shared region is
  // compared from the region's start, K, which the set's classes share.
  int pa = cg_layout_pos(a, slot);
  int k0 = 0, dk = 0;
  int rel;
  if (cg_layout_shared_loc(a, slot, &rel)) {
    int pb = cg_layout_peer_entry(a, b, slot);
    if (pb < 0) {
      *at = slot;
      return "member moved to a shared position";
    }
    k0 = cg_layout_tail_pos(a) + 1;
    dk = pb - pa;
  }
  for (int k = k0; k <= pa; k++) {
    int wa = cg_entry_width(a, k), wb = cg_entry_width(b, k + dk);
    Sym *pad;
    int ai = cg_layout_entry(a, k, &pad);
    *at = ai >= 0 ? ai : slot;
    if (wa == -2 || wb == -2) return "member absent";
    if (wa != wb) return "member width differs";
    Sym *pb;
    int bi = cg_layout_entry(b, k + dk, &pb);
    if ((ai == -2) != (bi == -2)) return "member width differs";  // a TAIL against a member
  }
  // At the slot itself `b` must hold a member, not a hole or a pad: a field
  // that moved to the shared region is not where `a` reads it.
  Sym *pb;
  if (cg_layout_entry(b, pa + dk, &pb) < 0) {
    *at = slot;
    return "member moved to a shared position";
  }
  *at = -1;
  return nullptr;
}

// Does `b`'s entry at the position of `a`'s member `slot` hold the same kind
// of value? A float only with a float, and an integer not with a pointer,
// None being one: a clone whose field is always None and one whose field is
// an int are equally wide, and `s.stop` read through the first's layout gave
// None for the second's 1 (issues/241). An entry nothing is known of agrees
// with either.
bool cg_layout_kind_agrees(Sym *a, Sym *b, int slot) {
  int kb = cg_layout_peer_entry(a, b, slot);
  if (kb < 0) return false;
  CGRepr ra = {CGRepr::UNTYPED, 8}, rb = ra;
  bool la = cg_entry_width(a, cg_layout_pos(a, slot), &ra) > 0, lb = cg_entry_width(b, kb, &rb) > 0;
  if ((la && ra.is_float()) != (lb && rb.is_float())) return false;
  if (!la || !lb) return true;
  return !((ra.kind == CGRepr::INT && rb.kind == CGRepr::POINTER) ||
           (ra.kind == CGRepr::POINTER && rb.kind == CGRepr::INT));
}

// ifa/206 step 2. The members of union `recv` that have field `symbol`
// live, with its index in each.
static void cg_union_field_members(Sym *recv, cchar *symbol, Vec<Sym *> &members, Vec<int> &slots) {
  if (!recv || recv->type_kind != Type_SUM || !symbol) return;
  for (Sym *m : recv->has) {
    if (!m || m == sym_nil_type || members.in(m)) continue;
    for (int i = 0; i < m->has.n; i++)
      if (m->has[i] && m->has[i]->name == symbol && cg_field_live(m, i)) {
        members.add(m);
        slots.add(i);
        break;
      }
  }
}

// Can objects of `b` be read through `a`'s layout at the field?
static bool cg_field_compatible(Sym *a, int sa, Sym *b, int sb) {
  int at;
  int ra, rb;
  bool shared_a = cg_layout_shared_loc(a, sa, &ra), shared_b = cg_layout_shared_loc(b, sb, &rb);
  if (shared_a != shared_b || ra != rb || cg_layout_mismatch(a, b, sa, &at)) return false;
  return cg_layout_kind_agrees(a, b, sa);
}

// Members that can be tag-tested, and that disagree somewhere.
static bool cg_union_read_disagrees(Vec<Sym *> &members, Vec<int> &slots) {
  if (members.n < 2) return false;
  for (Sym *m : members)
    if (!cg_has_classtag(m)) return false;  // no tag to test: the contract decides
  for (int k = 1; k < members.n; k++)
    if (!cg_field_compatible(members[0], slots[0], members[k], slots[k])) return true;
  return false;
}

// pyc issues/closed/244: the classes of union `recv` one store of `symbol`
// must serve: those with the field live (`live`, `slots`), and the rest.
static void cg_union_store_members(Sym *recv, cchar *symbol, Vec<Sym *> &live, Vec<int> &slots, Vec<Sym *> &dead) {
  cg_union_field_members(recv, symbol, live, slots);
  if (!live.n) return;
  for (Sym *m : recv->has)
    if (m && m != sym_nil_type && !live.in(m) && !dead.in(m)) dead.add(m);
}

// Can the field be stored into `b` through `a`'s layout? In a class whose
// field is dead (`sb` < 0) the store must still land on that field: an equal
// layout is not enough, since `b` can keep another field, one it reads, in
// the same place (a subclass's own `more` where the base has `n`).
static bool cg_store_compatible(Sym *a, int sa, Sym *b, int sb) {
  if (sb >= 0) return cg_field_compatible(a, sa, b, sb);
  int at;
  if (cg_layout_mismatch(a, b, sa, &at) || !cg_layout_kind_agrees(a, b, sa)) return false;
  Sym *pad;
  int bi = cg_layout_entry(b, cg_layout_peer_entry(a, b, sa), &pad);
  return bi >= 0 && b->has[bi] && b->has[bi]->name == a->has[sa]->name;
}

static bool cg_union_store_disagrees(Vec<Sym *> &live, Vec<int> &slots, Vec<Sym *> &dead) {
  for (int k = 1; k < live.n; k++)
    if (!cg_store_compatible(live[0], slots[0], live[k], slots[k])) return true;
  for (Sym *m : dead)
    if (!cg_store_compatible(live[0], slots[0], m, -1)) return true;
  return false;
}

static cchar *cg_period_symbol(PNode *n) {
  if (n->rvals.n < 4 || !n->rvals[3] || !n->rvals[3]->sym) return nullptr;
  Vec<Sym *> symbols;
  symbol_info(n->rvals[3], symbols);
  if (symbols.n == 1) return symbols[0]->name;
  if (n->rvals[3]->sym->is_symbol) return n->rvals[3]->sym->name;
  return nullptr;
}

// See cg_layout_plan above.
void cg_plan_shared_layout(FA *fa) {
  cg_layout_plan.clear();
  cg_layout_posv.clear();
  cg_layout_K.clear();
  cg_layout_bitbase.clear();
  cg_layout_words.clear();
  if (getenv("PYC_SHAREDLAYOUT") && !atoi(getenv("PYC_SHAREDLAYOUT"))) return;
  bool dbg = getenv("IFA_DBG_LAYOUT") != nullptr;
  // Classes that may be one value -- any union a live variable holds -- may
  // be blind-cast to each other (a receiver, a formal, a method slot), so
  // they form one SET. A field reached through a union in a set is SHARED in
  // the whole set: every class of the set that has it keeps it in one place,
  // not only the classes one access happened to see.
  std::map<int, int> upar;
  std::map<int, Sym *> usym;
  std::function<int(int)> ufind = [&](int x) {
    while (upar[x] != x) x = upar[x] = upar[upar[x]];
    return x;
  };
  auto link_sum = [&](Sym *t) {
    if (!t || t->type_kind != Type_SUM) return;
    int first = -1;
    for (Sym *m : t->has) {
      if (!m || !cg_has_classtag(m)) continue;
      if (!upar.count(m->id)) { upar[m->id] = m->id; usym[m->id] = m; }
      if (first < 0) first = m->id;
      else upar[ufind(m->id)] = ufind(first);
    }
  };
  // The classes a variable may hold: its codegen type's, and FA's for every
  // contour it had. A formal codegen types loosely (`_CG_any` self of a
  // hoisted `Enum.__str__`) still receives exactly the classes FA found.
  auto classes_of = [&](Var *v, Vec<Sym *> &out) {
    if (!v) return;
    if (v->type && v->type->type_kind == Type_SUM) {
      for (Sym *m : v->type->has)
        if (m && cg_has_classtag(m)) out.set_add(m);
    } else if (v->type && cg_has_classtag(v->type))
      out.set_add(v->type);
    form_Map(AVarMapElem, x, v->avars) {
      AVar *av = x->value;
      if (!av || !av->out) continue;
      for (CreationSet *cs : av->out->sorted)
        if (cs && cs->type && cg_has_classtag(cs->type)) out.set_add(cs->type);
    }
  };
  auto link = [&](Vec<Sym *> &cs) {
    int first = -1;
    for (Sym *m : cs) {
      if (!m) continue;
      if (!upar.count(m->id)) { upar[m->id] = m->id; usym[m->id] = m; }
      if (first < 0) first = m->id;
      else upar[ufind(m->id)] = ufind(first);
    }
  };
  std::vector<std::pair<std::vector<Sym *>, cchar *>> accesses;  // (receiver classes, field)
  for (Fun *f : fa->funs) {
    if (!f || !f->live) continue;
    for (PNode *n : f->fa_all_PNodes) {
      if (!n) continue;
      // A method call reads its slot through a field read that codegen's
      // send emission made dead (ifa/184: the send is emitted through the
      // slot directly), so a dead read still names a slot that is read.
      if (n->live) {
        for (Var *v : n->rvals) if (v) link_sum(v->type);
        for (Var *v : n->lvals) if (v) link_sum(v->type);
      }
      if (!n->prim || (n->prim->index != P_prim_period && n->prim->index != P_prim_setter)) continue;
      if (!n->live && n->prim->index != P_prim_period) continue;
      if (n->rvals.n < 4 || !n->rvals[1]) continue;
      Vec<Sym *> rc;
      classes_of(n->rvals[1], rc);
      std::vector<Sym *> recv;
      for (Sym *m : rc) if (m) recv.push_back(m);
      if (recv.size() < 2) continue;
      link(rc);
      if (cchar *sym = cg_period_symbol(n)) accesses.push_back({recv, if1_cannonicalize_string(if1, sym)});
    }
  }
  std::set<std::pair<int, cchar *>> shared;  // (set root, field)
  for (auto &ac : accesses) {
    int with = 0;
    for (Sym *m : ac.first)
      for (int i = 0; i < m->has.n; i++)
        // The member codegen resolves the name to: the first live one, as
        // cg_union_field_members takes it (a class can hold an untyped
        // member of the same name earlier).
        if (m->has[i] && m->has[i]->name && if1_cannonicalize_string(if1, m->has[i]->name) == ac.second &&
            cg_field_live(m, i) && cg_member_width(m, i) > 0) {
          ++with;
          break;
        }
    if (with >= 2) shared.insert({ufind(ac.first[0]->id), ac.second});
  }
  if (shared.empty()) return;
  std::vector<std::pair<Sym *, int>> keys;
  struct Group { std::vector<int> nodes; int order; };
  std::vector<Group> groups;
  for (auto &sh : shared) {
    Group g;
    g.order = INT_MAX;
    bool ok = true;
    int w0 = -1;
    bool f0 = false;
    for (auto &kv : usym) {
      if (ufind(kv.first) != sh.first) continue;
      Sym *c = kv.second;
      for (int i = 0; i < c->has.n; i++) {
        if (!c->has[i] || !c->has[i]->name || if1_cannonicalize_string(if1, c->has[i]->name) != sh.second) continue;
        if (!cg_field_live(c, i)) continue;  // as cg_union_field_members resolves it
        CGRepr r = {CGRepr::UNTYPED, 8};
        int w = cg_member_width(c, i, &r);
        if (w <= 0) continue;
        if (w0 < 0) { w0 = w; f0 = r.is_float(); }
        else if (w != w0 || r.is_float() != f0) ok = false;
        g.nodes.push_back((int)keys.size());
        keys.push_back({c, i});
        g.order = std::min(g.order, c->id * 4096 + i);
        break;
      }
    }
    if (!ok) {
      if (dbg) fprintf(stderr, "LAYOUT shared field '%s' differs in width by class, left to the check\n", sh.second);
      continue;
    }
    if (g.nodes.size() >= 2) groups.push_back(g);
  }
  if (groups.empty()) return;
  std::sort(groups.begin(), groups.end(), [](const Group &x, const Group &y) { return x.order < y.order; });
  // Classes connected by any group share one K and one sequence of groups.
  std::map<int, int> cpar;
  std::map<int, Sym *> csym;
  std::function<int(int)> cfind = [&](int x) {
    while (cpar[x] != x) x = cpar[x] = cpar[cpar[x]];
    return x;
  };
  for (Group &g : groups)
    for (int n : g.nodes) {
      Sym *c = keys[(size_t)n].first;
      if (!cpar.count(c->id)) { cpar[c->id] = c->id; csym[c->id] = c; }
    }
  for (Group &g : groups) {
    int r = cfind(keys[(size_t)g.nodes[0]].first->id);
    for (int n : g.nodes) cpar[cfind(keys[(size_t)n].first->id)] = r;
  }
  // Natural alignment (a power of two, at most 8). The C backend asserts the
  // result (_Static_assert) and the LLVM backend checks it (DataLayout), so
  // an error here is a compile failure, never a misread.
  auto prefix_end = [&](Sym *c, std::set<int> &moved) {
    int off = cg_has_classtag(c) ? 8 : 0;
    for (int i = 0; i < c->has.n; i++) {
      int w = cg_member_width(c, i);
      if (w <= 0) continue;
      int al = w >= 8 ? 8 : (w >= 4 ? 4 : (w >= 2 ? 2 : 1));
      off = (off + al - 1) / al * al + w;
    }
    (void)moved;
    return off;
  };
  std::map<int, int> compK, comp_words, comp_bits, comp_groups;
  for (auto &kv : csym) {
    int comp = cfind(kv.first);
    comp_bits[comp] = std::max(comp_bits[comp], kv.second->has.n);
  }
  for (Group &g : groups) comp_groups[cfind(keys[(size_t)g.nodes[0]].first->id)]++;
  for (auto &kv : csym) {
    std::set<int> none;
    int e = (prefix_end(kv.second, none) + 7) / 8 * 8;
    int comp = cfind(kv.first);
    compK[comp] = std::max(compK[comp], e);
    if (cg_unset_words(kv.second)) comp_words[comp] = 1;
  }
  for (auto &kv : csym) {
    Sym *c = kv.second;
    int comp = cfind(c->id);
    std::vector<int> mine_by_group(groups.size(), -1);
    std::set<int> moved;
    for (size_t gi = 0; gi < groups.size(); gi++)
      for (int n : groups[gi].nodes)
        if (keys[(size_t)n].first == c) {
          mine_by_group[gi] = keys[(size_t)n].second;
          moved.insert(keys[(size_t)n].second);
        }
    std::vector<CGLEntry> plan;
    std::vector<int> pos((size_t)c->has.n, -1);
    for (int i = 0; i < c->has.n; i++) {
      if (moved.count(i)) plan.push_back({CGL_HOLE, i, c->has[i]});
      else {
        pos[(size_t)i] = (int)plan.size();
        plan.push_back({CGL_MEMBER, i, nullptr});
      }
    }
    plan.push_back({CGL_TAIL, -1, nullptr});
    for (size_t gi = 0; gi < groups.size(); gi++) {
      if (cfind(keys[(size_t)groups[gi].nodes[0]].first->id) != comp) continue;
      int mine = mine_by_group[gi];
      if (mine >= 0) {
        pos[(size_t)mine] = (int)plan.size();
        plan.push_back({CGL_MEMBER, mine, nullptr});
      } else {
        Sym *rep = keys[(size_t)groups[gi].nodes[0]].first->has[keys[(size_t)groups[gi].nodes[0]].second];
        plan.push_back({CGL_GPAD, (int)gi, rep});
      }
    }
    cg_layout_K[c] = compK[comp];
    cg_layout_bitbase[c] = comp_bits[comp];
    if (comp_words.count(comp)) comp_words[comp] = (comp_bits[comp] + comp_groups[comp] + 1 + 63) / 64;
    cg_layout_plan[c] = plan;
    cg_layout_posv[c] = pos;
  }
  for (auto &kv : csym)
    if (comp_words.count(cfind(kv.first))) cg_layout_words.put(kv.second, comp_words[cfind(kv.first)]);
  if (dbg)
    for (auto &kv : csym) {
      Sym *c = kv.second;
      fprintf(stderr, "LAYOUT shared %d %s (K %d, words %d):", c->id, c->name ? c->name : "?", cg_layout_K[c],
              cg_layout_shared_words(c));
      for (CGLEntry &e : cg_layout_plan[c])
        if (e.kind == CGL_MEMBER) fprintf(stderr, " e%d", e.idx);
        else if (e.kind == CGL_HOLE) fprintf(stderr, " hole%d", e.idx);
        else if (e.kind == CGL_TAIL) fprintf(stderr, " |K|");
        else fprintf(stderr, " pad%d", e.idx);
      fprintf(stderr, "\n");
    }
}

// Do two clones of one class hold differently typed values in some member?
// A by-member reader (a `reads_fields` prim, e.g. a front end's value printer)
// interprets each member by its type, so such clones need distinct tags even
// when their layouts agree (an int64 and a pointer are both 8 bytes).
static bool cg_member_types_differ(Sym *a, Sym *b) {
  if (a->has.n != b->has.n) return true;
  for (int i = 0; i < a->has.n; i++) {
    Sym *ta = a->has[i] ? a->has[i]->type : nullptr;
    Sym *tb = b->has[i] ? b->has[i]->type : nullptr;
    if (ta != tb) return true;
  }
  return false;
}

// The demand of a `reads_fields` prim on argument type `t`: it reads every
// member of every record reachable from `t`, so every union it can reach that
// holds two member-type-disagreeing clones of one family must tell them apart.
static void cg_reads_fields_demand(Sym *t, Vec<Sym *> &visited, Vec<Sym *> &split, bool dbg) {
  if (!t || !visited.set_add(t)) return;
  if (t->type_kind == Type_SUM) {
    for (int i = 0; i < t->has.n; i++) {
      Sym *mi = t->has[i];
      if (!mi || mi == sym_nil_type || !cg_has_classtag(mi)) continue;
      for (int j = i + 1; j < t->has.n; j++) {
        Sym *mj = t->has[j];
        if (!mj || mj == sym_nil_type || !cg_has_classtag(mj)) continue;
        if (cg_tag_family(mi) != cg_tag_family(mj) || !cg_member_types_differ(mi, mj)) continue;
        Sym *fam = cg_tag_family(mi);
        if (split.set_add(fam) && dbg)
          fprintf(stderr, "LAYOUT concrete tags for '%s' (family %d): by-member read of a union\n",
                  fam->name ? fam->name : "?", fam->id);
      }
    }
    for (Sym *m : t->has) cg_reads_fields_demand(m, visited, split, dbg);
    return;
  }
  if (t->type_kind == Type_RECORD)
    for (Sym *h : t->has)
      if (h) cg_reads_fields_demand(h->type, visited, split, dbg);
}

// issues/219: the demand of a call whose candidates are clones of one
// function chosen by an argument's class (poly_dispatch_class_plan): two
// types of one family that the call passes there and that different clones
// take share a tag, which cannot tell them apart.
static void cg_arg_dispatch_demand(Fun *f, PNode *n, Vec<Sym *> &split, bool dbg) {
  Vec<Fun *> *fns = f->calls.get(n);
  if (!fns || fns->n < 2 || !(*fns)[0]) return;
  for (Fun *g : *fns)
    if (!g || g->sym != (*fns)[0]->sym) return;
  for (MPosition *p : (*fns)[0]->positional_arg_positions) {
    if (p->pos.n != 1) continue;
    int i = (int)Position2int(p->pos[0]) - 1;
    if (i < 0 || i >= n->rvals.n || !n->rvals[i] || !n->rvals[i]->type || n->rvals[i]->sym->is_symbol) continue;
    Sym *at = n->rvals[i]->type;
    if (at->type_kind != Type_SUM) continue;
    // Which clone takes each type the call passes here.
    Map<Sym *, int> owner;
    for (Sym *m : at->has)
      if (m && cg_has_classtag(m)) owner.put(m, clone_for_arg_type(f, n, fns, p, m) + 1);
    for (int a = 0; a < at->has.n; a++)
      for (int b = a + 1; b < at->has.n; b++) {
        Sym *x = at->has[a], *y = at->has[b];
        if (!cg_has_classtag(x) || !cg_has_classtag(y) || cg_tag_family(x) != cg_tag_family(y)) continue;
        int ox = owner.get(x), oy = owner.get(y);
        if (!ox || !oy || ox == oy) continue;
        Sym *fam = cg_tag_family(x);
        if (split.set_add(fam) && dbg)
          fprintf(stderr, "LAYOUT concrete tags for '%s' (family %d): an argument's class chooses the clone (%s:%d)\n",
                  fam->name ? fam->name : "?", fam->id, n->code ? n->code->pathname() : "?", n->code ? n->code->line() : 0);
      }
  }
}

void cg_plan_concrete_tags(FA *fa) {
  cg_split_tag_families.clear();
  bool dbg = getenv("IFA_DBG_LAYOUT") != nullptr;
  Vec<Sym *> split;
  Vec<Sym *> stamped;
  Vec<Sym *> rf_visited;
  // issues/277: a call that one tag for the family would leave undecided.
  cg_build_new_to_val_map(fa);
  cg_build_dispatch_arm_plans(fa);  // ifa/121
  for (auto &site : dispatch_arm_plans)
    if (site.key && site.value)
      for (auto &arm : *site.value)
        if (arm.key && arm.value->plan == ARM_BY_TYPE) split.set_add(arm.key);
  for (Fun *f : fa->funs) {
    if (!f || !f->live) continue;
    for (PNode *n : f->fa_all_PNodes) {
      if (n && !n->prim && n->live && n->code && n->code->kind == Code_SEND) cg_arg_dispatch_demand(f, n, split, dbg);
      if (!n || !n->prim) continue;
      if (n->prim->index == P_prim_new || n->prim->index == P_prim_clone || n->prim->index == P_prim_copy) {
        if (n->lvals.n == 1 && n->lvals[0]->type && cg_has_classtag(n->lvals[0]->type))
          stamped.set_add(n->lvals[0]->type);
        continue;
      }
      if (n->prim->index == P_prim_primitive && n->live && n->code && n->code->rvals.n > 1 &&
          n->code->rvals[1] && n->code->rvals[1]->name) {
        RegisteredPrim *rp = prim_get(n->code->rvals[1]->name);
        if (rp && rp->reads_fields)
          for (int a = 2; a < n->rvals.n; a++)
            if (n->rvals[a]) cg_reads_fields_demand(n->rvals[a]->type, rf_visited, split, dbg);
        continue;
      }
      if (n->prim->index == P_prim_setter && n->live && n->rvals.n > 3 && n->rvals[1] && n->rvals[1]->type) {
        Vec<Sym *> live, dead;
        Vec<int> slots;
        cg_union_store_members(n->rvals[1]->type, cg_period_symbol(n), live, slots, dead);
        if (!live.n || !cg_union_store_disagrees(live, slots, dead)) continue;
        // As for a read below: a class stored into and one that must not be
        // (or not that way) may not share a tag.
        for (int i = 0; i < live.n; i++) {
          for (int j = i + 1; j < live.n; j++)
            if (cg_tag_family(live[i]) == cg_tag_family(live[j]) &&
                !cg_store_compatible(live[i], slots[i], live[j], slots[j]))
              split.set_add(cg_tag_family(live[i]));
          for (Sym *m : dead)
            if (cg_tag_family(live[i]) == cg_tag_family(m) && !cg_store_compatible(live[i], slots[i], m, -1))
              split.set_add(cg_tag_family(m));
        }
        continue;
      }
      if (n->prim->index != P_prim_period || n->rvals.n < 4 || !n->rvals[1] || !n->rvals[1]->type) continue;
      if (!n->lvals.n || !n->lvals[0]->live) continue;
      if (n->lvals[0]->type && n->lvals[0]->type->type_kind == Type_FUN && n->creates) continue;  // a closure
      Vec<Sym *> members;
      Vec<int> slots;
      cg_union_field_members(n->rvals[1]->type, cg_period_symbol(n), members, slots);
      if (!cg_union_read_disagrees(members, slots)) continue;
      // The demand: two members that disagree and share a family share a
      // tag, which cannot tell them apart.
      for (int i = 0; i < members.n; i++)
        for (int j = i + 1; j < members.n; j++)
          if (cg_tag_family(members[i]) == cg_tag_family(members[j]) &&
              !cg_field_compatible(members[i], slots[i], members[j], slots[j])) {
            Sym *fam = cg_tag_family(members[i]);
            if (split.set_add(fam) && dbg)
              fprintf(stderr, "LAYOUT concrete tags for '%s' (family %d): read of '%s' in '%s' (%s:%d)\n",
                      fam->name ? fam->name : "?", fam->id, cg_period_symbol(n),
                      f->sym && f->sym->name ? f->sym->name : "?", n->code ? n->code->pathname() : "?",
                      n->code ? n->code->line() : 0);
          }
    }
  }
  split.set_to_vec();
  stamped.set_to_vec();
  for (Sym *fam : split) {
    Vec<Sym *> *ms = new Vec<Sym *>;
    for (Sym *t : stamped)
      if (cg_tag_family(t) == fam) ms->add(t);
    cg_split_tag_families.put(fam, ms);
  }
}

bool cg_union_read_arms(Fun *f, Sym *recv, cchar *symbol, Vec<Sym *> &members, Vec<int> &slots) {
  Vec<Sym *> all;
  Vec<int> all_slots;
  cg_union_field_members(recv, symbol, all, all_slots);
  if (!cg_union_read_disagrees(all, all_slots)) return false;
  // One arm per distinct tag. Two members sharing a tag were compatible
  // (else their family would be split), so the first serves for both and
  // the second is recorded as its blind cast by the emitter.
  Vec<cchar *> tags;
  for (int k = 0; k < all.n; k++) {
    cchar *tn = cg_tag_name(all[k]);
    bool seen = false;
    for (int a = 0; a < tags.n; a++)
      if (!strcmp(tags[a], tn)) {
        seen = true;
        cg_note_obligation(members[a], all[k], slots[a], 1, nullptr, f);
        break;
      }
    if (seen) continue;
    tags.add(tn);
    members.add(all[k]);
    slots.add(all_slots[k]);
  }
  return true;
}

bool cg_union_store_arms(Fun *f, Sym *recv, cchar *symbol, Vec<Sym *> &members, Vec<int> &slots) {
  Vec<Sym *> live, dead;
  Vec<int> live_slots;
  cg_union_store_members(recv, symbol, live, live_slots, dead);
  if (!live.n || !cg_union_store_disagrees(live, live_slots, dead)) return false;
  // Refused, not left to the layout contract: that compares sizes, and a
  // store through one layout could overwrite another class's field.
  for (Vec<Sym *> *v : {&live, &dead})
    for (Sym *m : *v)
      if (!cg_has_classtag(m))
        fail("a store to '%s' reaches classes that keep it at different places, and '%s' has no class tag to tell "
             "them apart (pyc issues/closed/244)",
             symbol, m->name ? m->name : "?");
  // One arm per distinct tag, as for a read. A class sharing an arm's tag is
  // recorded as that arm's blind cast.
  auto arm_of = [&](Sym *m) {
    for (int a = 0; a < members.n; a++)
      if (!strcmp(cg_tag_name(members[a]), cg_tag_name(m))) return a;
    return -1;
  };
  for (int k = 0; k < live.n; k++) {
    int a = arm_of(live[k]);
    if (a >= 0) {
      cg_note_obligation(members[a], live[k], slots[a], 1, nullptr, f);
      continue;
    }
    members.add(live[k]);
    slots.add(live_slots[k]);
  }
  for (Sym *m : dead)
    if (int a = arm_of(m); a >= 0) cg_note_obligation(members[a], m, slots[a], 1, nullptr, f);
  return true;
}

// issues/196: a clone or copy copies the source's bytes into the
// destination's layout, which another CreationSet of the same class may
// have laid out differently: a class default that only ever holds None is
// a pointer in the prototype, while an instance that also stores an int
// there holds a {None, int}. A member the destination cannot read through
// its own layout (cg_field_compatible, as a union read asks) is stored
// again, converted from the source's member, after the copy. Only when the
// two are the same field (its selector, as cg_union_field_members finds a
// field) and the destination's type admits every type the source's member
// can hold: otherwise the analysis has the copied value never read as the
// destination's, and there is nothing to convert it to.
static bool cg_type_admits(Sym *to, Sym *from) {
  if (to == from) return true;
  if (to->type_kind != Type_SUM) return false;
  if (from->type_kind != Type_SUM) return to->has.in(from);
  for (Sym *m : from->has)
    if (m && !to->has.in(m)) return false;
  return true;
}

void cg_copy_reconvert_slots(Sym *src, Sym *dst, Vec<int> &slots) {
  if (!src || !dst || src == dst || src->type_kind != Type_RECORD || dst->type_kind != Type_RECORD) return;
  int n = src->has.n < dst->has.n ? src->has.n : dst->has.n;
  for (int i = 0; i < n; i++)
    if (cg_field_live(dst, i) && cg_field_live(src, i) && src->has[i]->name == dst->has[i]->name &&
        cg_type_admits(dst->has[i]->type, src->has[i]->type) && !cg_field_compatible(dst, i, src, i))
      slots.add(i);
}

void cg_check_layout_contract() {
  int violations = 0;
  bool verbose = getenv("IFA_DBG_LAYOUT") != nullptr;
  // ifa/206: a narrowable obligation was recorded with the receiver's whole
  // type; expand it now, over the classes that reach, when those are known.
  int n_obl = cg_bc_to.n;
  for (int k = 0; k < n_obl; k++) {
    Fun *f = cg_bc_fun.v[k];
    if (!f) continue;
    Sym *a = cg_bc_to.v[k], *t = cg_bc_actual.v[k];
    Vec<Sym *> members, *reach = nullptr;
    cg_cast_members(a, t, cg_bc_slot.v[k], members);
    cchar *unknown = cg_reaching_types(f, cg_bc_formal.v[k], reach);
    for (Sym *m : members)
      if (unknown || reach->set_in(m)) cg_note_obligation(a, m, cg_bc_slot.v[k], cg_bc_field.v[k], nullptr, f);
    if (verbose) {
      fprintf(stderr, "LAYOUT reach fun=%d %s formal %d: %s", f->id, f->sym && f->sym->name ? f->sym->name : "?",
              cg_bc_formal.v[k], unknown ? unknown : "narrowed to");
      if (!unknown)
        for (Sym *c : *reach)
          if (c) fprintf(stderr, " %d", c->id);
      fprintf(stderr, " | members");
      for (Sym *m : members) fprintf(stderr, " %d:%s", m->id, cg_member_ctype(m, cg_bc_slot.v[k]));
      fprintf(stderr, " | cast_to %d\n", a->id);
    }
  }
  for (int k = 0; k < cg_bc_to.n; k++) {
    if (cg_bc_fun.v[k]) continue;  // expanded above
    Sym *a = cg_bc_to.v[k], *b = cg_bc_actual.v[k];
    int slot = cg_bc_slot.v[k];
    int at = -1;
    cchar *why = a == b ? nullptr : cg_layout_mismatch(a, b, slot, &at);
    if (!why && cg_bc_field.v[k] && !cg_layout_kind_agrees(a, b, slot)) {
      why = "the accessed member is a different kind of value in each";
      at = slot;
    }
    if (!why) continue;
    violations++;
    char detail[160] = "";
    if (at >= 0)
      snprintf(detail, sizeof(detail), " at e%d (%s vs %s)", at,
               cg_member_ctype(a, at) ? cg_member_ctype(a, at) : "<absent>",
               cg_member_ctype(b, at) ? cg_member_ctype(b, at) : "<absent>");
    char in_fun[200] = "";
    if (Fun *w = cg_bc_where.v[k]) {
      cchar *wn = w->sym && w->sym->name ? w->sym->name : "?";
      if (w->sym && w->sym->line() > 0)
        snprintf(in_fun, sizeof(in_fun), ", in '%s' (%s:%d)", wn, w->sym->pathname(), w->sym->line());
      else
        snprintf(in_fun, sizeof(in_fun), ", in '%s'", wn);
    }
    fprintf(stderr, "error: object layout: '%s' is blind-cast to '%s' and read at e%d, but %s%s%s\n",
            b->name ? b->name : "?", a->name ? a->name : "?", slot, why, detail, in_fun);
  }
  if (verbose)
    fprintf(stderr, "LAYOUT obligations=%d violations=%d\n", cg_bc_to.n, violations);
  // FATAL, in every mode -- deliberately not gated on `fruntime_errors`
  // like a type violation is. A type violation under `--permissive` has a
  // defined meaning: the program is accepted and a runtime check fires.
  // This has none. The emitted code reads one class's field through
  // another's layout, and what happens next is a wrong value or a
  // segfault with no diagnostic -- ifa/issues/123 traced `go`'s crash to
  // exactly that, `UCTNode::select` reading `e26` as a list where a
  // `Square` keeps an integer. There is nothing to be permissive about:
  // the alternative to failing here is emitting a program that lies.
  if (violations)
    fail("object layout contract violated at %d blind cast(s) -- see ifa/issues/123", violations);
}


Fun *cg_census_fun = nullptr;

void cg_trap_census(cchar *backend, cchar *kind, Fun *f) {
  static int on = -1;
  if (on < 0) on = getenv("IFA_DBG_TRAPS") != nullptr;
  if (!on) return;
  Sym *fs = f ? f->sym : nullptr;
  fprintf(stderr, "TRAP %s %s %s:%d\n", backend, kind, fs && fs->name ? fs->name : "?", fs ? fs->id : -1);
}

cchar *cg_trap_c_at(cchar *s, int line) {
  cchar *k = strstr(s, "runtime error: ");
  if (!k) return s;
  k += strlen("runtime error: ");
  cchar *e = k;
  while (*e && *e != '"' && *e != '\\') e++;
  char buf[128];
  int n = (int)(e - k) < 127 ? (int)(e - k) : 127;
  memcpy(buf, k, n);
  buf[n] = 0;
  for (char *c = buf; *c; c++)
    if (*c == ' ') *c = '_';
  char kind[160];
  snprintf(kind, sizeof(kind), "%s@cg.cc:%d", buf, line);
  cg_trap_census("c", kind, cg_census_fun);
  return s;
}

// Issue 028 Bug A — pick a non-nil component of a union
// receiver for getter/setter codegen.
//
// pyc's `is None` narrowing in IFA only attaches a
// type-predicate restrict to the SSU view of the
// conditional's operand temp.  A fresh re-read of the
// same property in the body (e.g. `self.min.next` after
// `if self.min is None`) creates a NEW period SEND whose
// receiver var has the full union type (None | Node).
//
// At codegen time, getter/setter resolved the field via
// `obj = recv->type; if (obj->type_kind == Type_SUM)
// obj = obj->has[0]` — i.e. blindly took the first union
// component, which for typical orderings is `nil_type`.
// `nil_type` has no fields; the result was a cast to
// `_CG_nil_type` (a `void *` typedef) followed by
// `->eN`, which fails to compile.
//
// Soundness: at runtime, the receiver's value in the
// narrowed branch is non-None (the IF guarded it), so
// emitting code assuming the non-None component is the
// correct semantic.  Picking it here matches what
// `assign_type_cg_strings_pass2` does at the SUM-sym
// level for cg_string assignment (the 2-element
// `None | T` shortcut).
//
// Strategy: search the union for a component whose
// `has` list contains a field named `symbol`.  If none
// found, fall back to the historical `obj->has[0]` so
// the getter's "not a field" refusal still fires for
// genuinely-unresolvable cases.
Var *cg_meta_proto_var(Sym *meta) {
  if (!meta || !meta->is_meta_type) return nullptr;
  Sym *cls = meta->meta_type;
  if (!cls || cls == meta || !cls->self || cls->self == cls) return nullptr;
  return cls->self->var;
}

bool cg_class_read_arms(Sym *recv, cchar *symbol, Vec<Sym *> &classes, Vec<Var *> &protos, Vec<int> &slots,
                        std::string &why) {
  if (!recv || recv->type_kind != Type_SUM || !symbol) return false;
  Vec<Sym *> metas;
  Sym *other = nullptr;
  for (Sym *m : recv->has)
    if (m && m->is_meta_type) metas.add(m);
    else if (m && m != sym_nil_type) other = m;  // None raised before the read
  if (!metas.n || (metas.n == 1 && !other)) return false;
  if (other) {
    why = std::string("the value may be a class or an instance ('") + (other->name ? other->name : "?") + "')";
    return true;
  }
  for (Sym *m : metas) {
    Sym *c = cg_class_value_of(m);
    Var *pv = cg_meta_proto_var(m);
    Sym *pt = pv ? pv->type : nullptr;
    int slot = -1;
    if (c && pt)
      for (int i = 0; i < pt->has.n; i++)
        if (pt->has[i] && symbol == pt->has[i]->name) slot = i;
    if (slot < 0) {
      why = std::string("it is not an attribute kept by class '") +
            (m->meta_type && m->meta_type->name ? m->meta_type->name : "?") + "'";
      return true;
    }
    if (classes.in(c)) continue;
    classes.add(c);
    protos.add(pv);
    slots.add(slot);
  }
  return true;
}

// issues/220: a tuple instance of a class (a NamedTuple) holds only its
// elements; a class attribute read through it (`p._fields`) reads the
// class's prototype, as FA's P_prim_period does.
Var *cg_tuple_instance_proto_var(Sym *obj) {
  if (!obj || obj->is_meta_type || !obj->creators.n || !is_tuple_instance_cs(obj->creators[0])) return nullptr;
  Sym *cls = obj->creators[0]->sym;
  if (!cls || cls == sym_tuple || !cls->self || cls->self == cls) return nullptr;
  return cls->self->var;
}

Sym *resolve_union_receiver(Sym *obj, cchar *symbol) {
  if (!obj || obj->type_kind != Type_SUM) return obj;
  if (symbol) {
    for (Sym *component : obj->has) {
      if (!component || component == sym_nil_type) continue;
      for (Sym *field : component->has) {
        if (field && field->name == symbol) return component;
      }
    }
  }
  if (obj->has.n > 0) {
    for (Sym *component : obj->has) {
      if (component && component != sym_nil_type) return component;
    }
    return obj->has[0];
  }
  return obj;
}

Sym *resolve_union_store(Sym *obj, cchar *symbol) {
  if (obj && symbol && obj->type_kind == Type_SUM)
    for (Sym *component : obj->has) {
      if (!component || component == sym_nil_type) continue;
      for (int i = 0; i < component->has.n; i++)
        if (component->has[i] && component->has[i]->name == symbol && cg_field_live(component, i)) return component;
    }
  return resolve_union_receiver(obj, symbol);
}

// See codegen_common.h (ifa/200 A3).
int cg_const_if_successor(FA *fa, PNode *n) {
  if (!fa || !n || n->rvals.n == 0 || !n->rvals.v[0]) return -1;
  Sym *s = n->rvals.v[0]->sym;
  if (fa->type_world.true_type && s == fa->type_world.true_type->v[0]->sym) return 0;
  if (fa->type_world.false_type && s == fa->type_world.false_type->v[0]->sym) return 1;
  return -1;
}

// issues/085, confirmed with instrumentation since removed: a condition
// that never resolved has exactly void_type's Sym as its type, while a
// constant fold that is not Sym-identical to true/false (`a and b and c`
// folded one layer early) has a real type (`bool`; tests/my_bool4.py).
bool cg_is_unresolved_condition(FA *fa, Var *cond) {
  if (!cond) return false;
  if (!cond->type) return true;  // ifa/102: NOTYPE is no longer voided
  return fa && fa->type_world.void_type && fa->type_world.void_type->n > 0 &&
         cond->type == fa->type_world.void_type->v[0]->type;
}

bool cg_if_traps_unresolved(FA *fa, PNode *n) {
  if (!n || !n->code || n->code->kind != Code_IF || !n->live || !n->fa_live || n->rvals.n == 0) return false;
  if (cg_const_if_successor(fa, n) >= 0) return false;
  bool succ_live = false;
  for (PNode *s : n->cfg_succ)
    if (s && s->live && s->fa_live) succ_live = true;
  return succ_live && cg_is_unresolved_condition(fa, n->rvals.v[0]);
}

bool poly_dispatch_tag_arm(Sym *rt) { return rt && cg_has_classtag(rt) && cg_get_string(rt); }

// ifa/200 A3: was one loop in each backend.
Sym *poly_dispatch_closure_carrier(Fun *candidate, int *rval_idx) {
  if (!candidate || !candidate->sym) return nullptr;
  MPosition p;
  p.push(1);
  for (int pi = 0; pi < candidate->sym->has.n + 2; pi++) {
    MPosition *cp = cannonicalize_mposition(p);
    p.inc();
    Var *argv = candidate->args.get(cp);
    if (!argv || !argv->type) continue;
    // The first typed formal decides. By NAME, which AGENTS.md forbids:
    // the frontend marks a carrier only by naming its class `__closure__`
    // (python_ifa_build_syms.cc). Kept in this one place until it carries
    // a structural mark.
    if (argv->type->name && !strcmp(argv->type->name, "__closure__") && cg_has_classtag(argv->type)) {
      if (rval_idx) *rval_idx = (int)Position2int(cp->pos[0]) - 1;
      return argv->type;
    }
    return nullptr;
  }
  return nullptr;
}

// -------------------------------------------------------------
// Slot elision (ifa/123), shared by both backends since ifa/201
// -------------------------------------------------------------

// ifa/issues/123: drop method slots nothing ever READS.
//
// FA's call graph is precise, so a call it resolves to one target is
// emitted as a DIRECT call and touches no slot. Measured: 93-98% of
// method slots are written into the vtable and never read
// (IFA_DBG_SLOTUSE). Those cost 8 bytes per instance plus the store that
// initialises them.
//
// Readership can only be known by EMITTING, so this makes a throwaway
// pass first -- every body into a memstream that is immediately
// discarded -- purely to populate cg_slot_use_*. The bodies are already
// buffered this way for function DCE further down, so the cost is one
// extra emission of each function.
//
// The elision itself is `has[i]->type = nullptr`, which is the existing
// issues/055 + issues/121 placeholder path, not a new mechanism: the
// struct emitter then writes a ZERO-WIDTH `char eN[0]`, keeping the eN
// numbering dense (issues/055 measured that removing the slot outright
// breaks bh/block/chull/doom/rubik/softrender), and `cg_field_live`
// becomes false so the polymorphic-slot store, the getter and the setter
// all elide it by the tests they already apply.
// ifa/issues/123: compute which (class, slot) pairs are READ, WITHOUT
// emitting.
//
// The first attempt discovered readership by emitting every body into a
// throwaway buffer. That does not work: `write_c` is not idempotent, and
// a second emission corrupts compiler state -- measured, 218 of 327
// tests fail with the discovery pass alone and the elision suppressed.
//
// So compute it directly, reusing the SAME helpers codegen uses at each
// read site rather than restating their logic, which is what makes this
// safe from drift (the objection that retired the earlier name-matching
// analysis). There are exactly two ways a class member is read:
//
//   1. the P_prim_period getter, whose receiver class is
//      `resolve_union_receiver(n->rvals[1]->type, selector)` and whose
//      selector comes from `symbol_info` -- both called here verbatim;
//   2. the classtag dispatch, whose (class, slot) pairs come from
//      `poly_dispatch_classtag_targets` -- called here verbatim, on the
//      same `f->calls.get(pn)` candidate set with the same
//      `poly_dispatch_directly_owned` filter.
Vec<Vec<Sym *> *> cg_recv_groups;  // classes sharing one receiver

static void cg_compute_slot_reads(FA *fa) {
  cg_recv_groups.clear();
  cg_slot_use_cls.clear();
  cg_slot_use_idx.clear();
  cg_slot_use_rd.clear();
  for (Fun *f : fa->funs) {
    if (!f->live) continue;
    for (PNode *pn : f->fa_all_PNodes) {
      if (!pn || !pn->live) continue;
      if (pn->prim && pn->prim->index == P_prim_period && pn->rvals.n > 3) {
        Vec<Sym *> symbols;
        symbol_info(pn->rvals[3], symbols);
        cchar *symbol = nullptr;
        if (symbols.n == 1)
          symbol = symbols[0]->name;
        else if (pn->rvals[3]->sym && pn->rvals[3]->sym->is_symbol)
          symbol = pn->rvals[3]->sym->name;
        // Classes reached through ONE receiver must agree on which slots
        // exist: eliding a name on one and not its sibling changes the
        // byte offsets and breaks the blind cast (measured -- richards:
        // "'HandlerTaskRec' is blind-cast to 'IdleTaskRec' ... member
        // width differs at e12 (_CG_void vs <placeholder>)"). Record the
        // co-occurring sets so readership can be unioned over them.
        if (symbol && pn->rvals[1]->type && pn->rvals[1]->type->type_kind == Type_SUM) {
          Vec<Sym *> *grp = new Vec<Sym *>;
          for (Sym *mem : pn->rvals[1]->type->has) if (mem && mem->type_kind == Type_RECORD) {
            bool dup = false;
            for (Sym *x : *grp) if (x == mem) { dup = true; break; }
            if (!dup) grp->add(mem);
          }
          if (grp->n > 1) cg_recv_groups.add(grp);
        }
        if (symbol && pn->rvals[1]->type) {  // issues/258
          Vec<Sym *> cs;
          Vec<Var *> protos;
          Vec<int> cslots;
          std::string why;
          if (cg_class_read_arms(pn->rvals[1]->type, symbol, cs, protos, cslots, why))
            for (int i = 0; i < cs.n; i++)
              if (cg_field_live(protos[i]->type, cslots[i])) cg_note_slot_use(protos[i]->type, cslots[i], 1);
        }
        if (symbol && pn->rvals[1]->type) {
          Sym *obj = resolve_union_receiver(pn->rvals[1]->type, symbol);
          if (obj)
            for (int i = 0; i < obj->has.n; i++)
              if (obj->has[i] && obj->has[i]->name && symbol == obj->has[i]->name && cg_field_live(obj, i)) {
                cg_note_slot_use(obj, i, 1);
                break;
              }
        }
      }
      // Writes, computed the same way: the setter resolves its receiver
      // with the very same symbol_info + resolve_union_store pair.
      if (pn->prim && pn->prim->index == P_prim_setter && pn->rvals.n > 3) {
        cchar *symbol = pn->rvals[3]->sym && pn->rvals[3]->sym->is_symbol ? pn->rvals[3]->sym->name : nullptr;
        if (!symbol) {
          Vec<Sym *> symbols;
          symbol_info(pn->rvals[3], symbols);
          if (symbols.n == 1) symbol = symbols[0]->name;
        }
        if (symbol && pn->rvals[1]->type) {
          Sym *obj = resolve_union_store(pn->rvals[1]->type, symbol);
          if (obj)
            for (int i = 0; i < obj->has.n; i++)
              if (obj->has[i] && symbol == obj->has[i]->name) { cg_note_slot_use(obj, i, 0); break; }
        }
      }
      // Record construction writes every live field positionally.
      if (pn->prim && pn->prim->index == P_prim_make && pn->lvals.n && pn->lvals[0]->type) {
        Sym *rec = pn->lvals[0]->type;
        if (rec->type_kind == Type_RECORD && rec->has.n)
          for (int i = 3; i < pn->rvals.n; i++) cg_note_slot_use(rec, i - 3, 0);
      }
      // ifa/153: and a record is also READ POSITIONALLY. The comment above
      // this scan claims "both sides are computed structurally above", but
      // only NAMED access was: the getter's `resolve_union_receiver` needs a
      // symbol, and a tuple has none. `x, y, z = a, b, c` lowers to a
      // P_prim_index_object per element with a CONSTANT index, and none of
      // them was ever counted as a read.
      //
      // That is not a missed optimisation, it is a wrong answer. Elision
      // groups on `cs->sym`, which is `sym_tuple` for EVERY tuple in the
      // program, so one verdict per slot index covers all of them: a
      // 2-tuple's leftover `has[2]` is bottom, nothing recorded a read, and
      // slot 2 was elided on every tuple -- including `chull`'s
      // `x,y,z = 2*random()-1, ...`, whose z then stayed 0 so every sphere
      // point was coplanar and the program raised
      // "DoubleTriangle: All points are coplanar!".
      //
      // A NON-constant index can reach any slot, so it marks them all.
      if (pn->prim && pn->prim->index == P_prim_index_object) {
        int o = (pn->rvals.n && pn->rvals.v[0]->sym == sym_primitive) ? 2 : 1;
        if (pn->rvals.n > o) {
          Sym *t = pn->rvals[o]->type;
          if (t && t->type_kind == Type_RECORD && t->has.n) {
            cchar *k = (pn->rvals.n > o + 1 && pn->rvals[o + 1]->sym) ? pn->rvals[o + 1]->sym->constant : nullptr;
            if (k) {
              int fidx = atoi(k);
              if (fidx < 0) fidx += t->has.n;
              if (fidx >= 0 && fidx < t->has.n) cg_note_slot_use(t, fidx, 1);
            } else
              for (int i = 0; i < t->has.n; i++) cg_note_slot_use(t, i, 1);
          }
        }
      }
      Vec<Fun *> *fns = f->calls.get(pn);
      if (fns && fns->n > 1) {
        Vec<cchar *> directly_owned;
        poly_dispatch_directly_owned(fns, directly_owned);
        for (Fun *cand : *fns) {
          if (!cand || !cand->sym) continue;
          Vec<Sym *> rts;
          Vec<int> rt_slots, rt_ridxs;
          poly_dispatch_classtag_targets(cand, pn, directly_owned, rts, rt_slots, rt_ridxs);
          for (int ri = 0; ri < rts.n; ri++)
            cg_note_slot_use(rts[ri], rt_slots[ri] >= 0 ? rt_slots[ri] : cg_class_value_carrier_slot(cand, pn, rts[ri]),
                             1);
          // The classes one dispatch spans are blind-cast to each other,
          // so they must agree on which slots exist. clone.cc's
          // collect_prefix_groups only inspects P_prim_period receivers
          // and therefore misses a DISPATCH-only union -- measured:
          // `PREFIX groups=0` on tests/list_index_type_mismatch_salvage,
          // whose whole subject is a Basic_block|Union_find_node union.
          if (rts.n > 1) {
            Vec<Sym *> *grp = new Vec<Sym *>;
            for (int ri = 0; ri < rts.n; ri++) {
              bool dup = false;
              for (Sym *x : *grp) if (x == rts[ri]) { dup = true; break; }
              if (!dup && rts[ri]) grp->add(rts[ri]);
            }
            if (grp->n > 1) cg_recv_groups.add(grp);
          }
        }
      }
    }
  }
}

// ifa/issues/123: drop method slots nothing ever READS.
//
// The elision is `has[i]->type = nullptr`, which is the existing
// issues/055 + issues/121 placeholder path rather than a new mechanism:
// the struct emitter then writes a ZERO-WIDTH `char eN[0]`, keeping the
// eN numbering dense (issues/055 measured that removing a slot outright
// breaks bh/block/chull/doom/rubik/softrender), and `cg_field_live`
// becomes false so the polymorphic-slot store, the getter and the setter
// all elide it by tests they already apply. The struct emitter does NOT
// consult cg_field_live -- it checks `!has[i]->type` -- so nulling the
// type is the only lever that reaches it.
extern Vec<Vec<Sym *> *> ifa_prefix_groups;

// ifa/issues/123: ON BY DEFAULT since 2026-09-03. Corpus `-m check` A/B
// against the defaults baseline (`check__PYC_CLASSEQ_2_PYC_PREFIX_LAYOUT_1__d2742efa`):
// compile_fail 2 -> 2, run_fail 43 -> 40, stdout_differs 24 -> 24. Three
// programs that timed out now complete (chaos, path_tracing, score4),
// consistent with structs shrinking 80%. `PYC_ELIDE_SLOTS=0` disables.
static int elide_slots_enabled() {
  static int e = -1;
  if (e < 0) e = getenv("PYC_ELIDE_SLOTS") ? atoi(getenv("PYC_ELIDE_SLOTS")) : 1;
  return e;
}

void cg_elide_unread_slots(FA *fa) {
  if (!elide_slots_enabled()) return;
  cg_compute_slot_reads(fa);
  // No name matching anywhere here (CLAUDE.md, "Never analyse or decide
  // by NAME"). The old filter asked "does some function share this
  // member's name?" to guess method-vs-data, which counts a data field
  // whose name coincides with a function and misses the converse. The
  // method/data question does not need answering: a member that is
  // NEITHER READ NOR WRITTEN is dead whichever it is, and both sides are
  // computed structurally above -- reads from the getter's own
  // resolve_union_receiver and from poly_dispatch_classtag_targets over
  // the call graph's candidate sets, writes from the setter's identical
  // resolution and from record construction.
  // Clones of ONE class must agree. `compute_member_types` gives each
  // clone its own member types, so a field that is bottom (sym_void) in
  // one contour is `_CG_int64` in another -- eliding the first and not
  // the second makes their layouts differ at that slot, which the
  // contract check reports as "'T' is blind-cast to 'T' ... member width
  // differs" (tests/deepcopy_objects). Grouped on `cs->sym`, the
  // original class, which is CreationSet identity rather than a name.
  // Decided per CLASS and applied to every clone, rather than requiring
  // every clone to be independently elidable.
  //
  // Root cause of why that distinction matters (tests/deepcopy_objects):
  // slot e15 of `T` is named `v` -- and `class T` has no field `v`. It
  // is `Node`'s, promoted onto T as a PHANTOM by a union receiver
  // reaching `.v` through the synthesized __deepcopy__. The same
  // mechanism as bh's Cell.acc/vel (issues/039) and go's UCTNode.color.
  // The clones then disagree only because the phantom is typed in the
  // contours that saw the write and bottom in the others.
  //
  // So requiring all clones to agree was papering over an imprecision:
  // it collapsed the elided count ~425 -> 5-28 to accommodate a field
  // that should not exist. Eliding uniformly when NO clone reads the
  // slot keeps every clone's layout identical -- which is what the
  // blind cast needs -- and does not care whether the phantom happened
  // to acquire a type.
  // Is this member FUNCTION-VALUED, structurally?
  //
  // Measured on richards: only 26 of 1719 members are literally Type_FUN
  // or sym_void, which is why the first filter elided almost nothing.
  // The real shapes are a monomorphic method slot, whose type is the
  // Fun's own Sym (type_kind Type_NONE, `fun` set), and a slot holding
  // several clones, whose type is a Type_SUM of those -- 1194 and 60 of
  // richards' members respectively.
  auto is_fn_sym = [](Sym *x) { return x && (x->is_fun || x->fun || x->type_kind == Type_FUN); };
  auto fn_valued = [&](Sym *t) {
    if (!t) return false;
    if (t == sym_void) return true;
    if (is_fn_sym(t)) return true;
    if (t->type_kind == Type_SUM && t->has.n) {
      for (Sym *x : t->has)
        if (!is_fn_sym(x)) return false;
      return true;
    }
    return false;
  };
  // One verdict per (class, slot), applied to EVERY clone -- the type
  // test included. Testing the type per clone is what left the last
  // divergence: `v` is int64 in the clones that saw the write and void
  // in the others, so a per-clone type filter elided it in some and not
  // others, which is the very layout split being fixed.
  //
  // A slot qualifies when no clone reads it AND some clone has it
  // function-typed or bottom. Bottom in SOME clone but not others is
  // the phantom's own signature: a field the class really declares is
  // observed in every contour, whereas one promoted onto it by a union
  // receiver is not.
  // Elidable for ONE class, ignoring the union constraint.
  auto elidable_bare = [&](Sym *csym, int i) {
    bool any_voidish = false;
    for (CreationSet *o : fa->css) {
      if (!o || o->sym != csym || !o->type || i >= o->type->has.n) continue;
      Sym *m = o->type->has[i];
      if (!m || !m->type) continue;
      if (fn_valued(m->type)) any_voidish = true;
      for (int k = 0; k < cg_slot_use_cls.n; k++)
        if (cg_slot_use_cls.v[k] == o->type && cg_slot_use_idx.v[k] == i && cg_slot_use_rd.v[k]) return false;
    }
    return any_voidish;
  };
  // A blind cast requires the classes it spans to AGREE on which slots
  // exist. That relation is exactly the union receiver: resolving a
  // Type_SUM to one member casts from every other member to it, so all
  // record members of any such receiver must reach the same verdict at
  // a given index. Without this, `Basic_block` was elided at e0 and
  // `Union_find_node` was not, and the contract check reported the
  // width mismatch (tests/list_index_type_mismatch_salvage).
  // NOTE: a union-receiver group constraint was tried here twice (one
  // group at a time, then merged into connected components) and made
  // things WORSE both times -- 302/7 against 308/1 -- while introducing
  // fresh generator/exception failures, because building the components
  // mixes plib's set-mode and vector-mode Vec. Left out; the single
  // remaining failure is root-caused below instead.
  // The cross-class group constraint is NOT applied. Three attempts --
  // per group, merged into connected components, and with plain vector
  // ops after suspecting plib's set/vector duality -- all made things
  // WORSE than none (302/7, 302/7, 300/9 against 308/1), which is not
  // what a purely restrictive rule can do and means the constraint is
  // not modelling the real relation. Recorded in ifa/issues/123; the
  // one remaining failure is root-caused there rather than papered over.
  // Classes reached through one union receiver must agree on which slots
  // exist, or eliding on one and not another splits their layouts --
  // richards: "'HandlerTaskRec' is blind-cast to 'IdleTaskRec' ... member
  // width differs at e13". The grouping comes from clone.cc's
  // collect_prefix_groups, the analysis that already computes exactly
  // this relation; three attempts at rebuilding it here from receivers
  // were all wrong (302/7, 302/7, 300/9 against 308/1).
  auto elidable_for_class = [&](Sym *csym, int i) {
    if (!elidable_bare(csym, i)) return false;
    for (Vec<Sym *> *g : ifa_prefix_groups) {
      if (!g) continue;
      bool member = false;
      for (Sym *x : *g) if (x == csym) { member = true; break; }
      if (!member) continue;
      for (Sym *o : *g)
        if (o && o != csym && !elidable_bare(o, i)) return false;
    }
    return true;
  };
  // DECIDE, then APPLY. Nulling `m->type` while still deciding makes a
  // class's verdict depend on whether its group-mates were processed
  // first: `elidable_bare` reads `m->type`, so a group-mate already
  // nulled reads as not-elidable and the constraint answers differently
  // depending on iteration order. That is how `Exception` kept e0 while
  // `StopIteration` -- same prefix group, same slot -- lost it
  // ("member width differs at e0, _CG_void vs <placeholder>"). Collect
  // every (member Sym) to null first, mutate nothing until the whole
  // decision is made.
  Vec<Sym *> to_null;
  Vec<Sym *> to_null_owner;  // parallel: the class each member belongs to
  long elided = 0;
  Vec<Sym *> seen;
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->type || !seen.set_add(cs->type)) continue;
    Sym *t = cs->type;
    // A CLOSURE is not a vtable user. Its slots are read positionally by
    // `write_c_apply_arg` (`->e0` chains and `->e1`) and written by the
    // `P_prim_period`-creates-a-closure path -- neither goes through the
    // getter or the classtag dispatch, so this analysis cannot see them
    // and would elide the closure's own function slot. Measured: doing
    // so breaks all seven closure tests. Excluded structurally on
    // type_kind, not by name.
    // Only USER RECORDS. A builtin container (`list`, `dict`, `set`,
    // `str` -- Type_PRIMITIVE) has a layout the C RUNTIME knows
    // independently: `pyc_c_runtime.h`'s `_CG_list_ptr` and friends index
    // the structure directly, so removing a member corrupts the heap
    // rather than merely shrinking a struct. Bisecting kanoodle
    // per class landed exactly there -- classes 0-163 (all Type_RECORD)
    // elide cleanly and the 164th, `list`, is the one that segfaults.
    // A closure (Type_FUN) is excluded for the separate reason that
    // `write_c_apply_arg` reads its slots positionally.
    // Exclude only the types whose layout the C RUNTIME knows
    // independently: `pyc_c_runtime.h`'s `_CG_list_ptr` and friends index
    // a list's structure directly, so removing a member there corrupts
    // the heap rather than shrinking a struct. Bisecting kanoodle per
    // class landed on exactly `list`.
    //
    // NOT "records only": eliding the other non-record classes turns out
    // to be NECESSARY, not merely harmless. Excluding all 109 of them
    // (leaving 56 records) crashes, while excluding `list` alone -- 164
    // of 165 classes elided -- runs. Partial elision leaves layouts
    // mutually inconsistent, so the safe configurations are "everything
    // except what the runtime indexes", not "only what looks like a user
    // class".
    if (cs->sym == sym_list || cs->sym->is_vector || sym_list->specializers.set_in(cs->sym)) continue;
    // issues/220: an instance of a tuple subclass shares `cs->sym` with its
    // class's prototype, whose slot i is a method; the verdict for that
    // slot is not about the tuple's element i, which the runtime indexes.
    if (is_tuple_instance_cs(cs)) continue;
    if (t->type_kind == Type_FUN) continue;
    // PYC_ELIDE_SLOTS=2 (experiment): skip any class that participates
    // in a union receiver at all. Eliding shrinks a struct, and a blind
    // cast to a LARGER sibling then writes past the allocation -- the
    // layout contract only validates slots that are READ, so a write
    // through the cast is uncovered. Tests whether that is what corrupts
    // the GC free list on kanoodle and richards.
    if (elide_slots_enabled() == 2) {
      bool grouped = false;
      for (Vec<Sym *> *g : ifa_prefix_groups) {
        if (!g) continue;
        for (Sym *x : *g) if (x == cs->sym) { grouped = true; break; }
        if (grouped) break;
      }
      if (grouped) continue;
    }
    for (int i = 0; i < t->has.n; i++) {
      Sym *m = t->has[i];
      if (!m || !m->type) continue;
      // Structural, not by name: only a member whose inferred TYPE is a
      // function (a populated dispatch slot) or `void` (a slot the
      // registry declared and never stored into) is a candidate. A data
      // field has a concrete data type and is excluded by that alone --
      // no need to ask the unanswerable "is this name a method", which
      // counted data fields whose name coincided with a function.
      //
      // "Neither read nor written" was tried instead, to drop the
      // method/data question entirely, and is too aggressive: 50 of 327
      // tests fail, because the WRITE side has paths not modelled here
      // (closure construction, the tuple-list stores, destruct_prim).
      bool read = !elidable_for_class(cs->sym, i);
      if (read) continue;
      to_null.add(m);  // applied below, after every verdict is decided
      to_null_owner.add(cs->sym);
      elided++;
    }
  }
  if (getenv("IFA_DBG_STRUCT")) {
    Vec<Sym *> seen2;
    for (CreationSet *cs : fa->css) {
      if (!cs || !cs->type || !cs->sym || !seen2.set_add(cs->type)) continue;
      if (!cs->sym->name || strcmp(cs->sym->name, getenv("IFA_DBG_STRUCT"))) continue;
      fprintf(stderr, "[struct] --- clone of %s (cs#%d) ---\n", cs->sym->name, cs->id);
      for (int i = 12; i < cs->type->has.n && i < 20; i++) {
        Sym *cl = cs->type->has[i];
        Sym *orig = (i < cs->sym->has.n) ? cs->sym->has[i] : nullptr;
        fprintf(stderr, "[struct] e%-2d %-16s clone(is_fun=%d fun=%d in=%s) orig(is_fun=%d fun=%d)\n", i,
                cl && cl->name ? cl->name : "?", cl ? cl->is_fun : -1, cl && cl->fun ? 1 : 0,
                cl && cl->in && cl->in->name ? cl->in->name : "-", orig ? orig->is_fun : -1,
                orig && orig->fun ? 1 : 0);
      }
    }
  }
  // PYC_ELIDE_LIMIT=N: apply only the first N elisions, to bisect which
  // one introduces a runtime fault.
  // Bisect PER CLASS, all-or-nothing. Cutting the flat member list at N
  // leaves classes half-elided, and the layout contract then fails the
  // COMPILE (rc=127, no binary) -- which made a by-count bisect useless:
  // limit=800 ran, 900 and 1000 failed to build, and the full 1063
  // compiled and then segfaulted.
  int limit = getenv("PYC_ELIDE_LIMIT") ? atoi(getenv("PYC_ELIDE_LIMIT")) : -1;
  Vec<Sym *> owners;
  for (Sym *o : to_null_owner) {
    bool dup = false;
    for (Sym *x : owners) if (x == o) { dup = true; break; }
    if (!dup) owners.add(o);
  }
  int applied = 0;
  for (int k = 0; k < to_null.n; k++) {
    if (limit >= 0) {
      int oi = -1;
      for (int j = 0; j < owners.n; j++) if (owners.v[j] == to_null_owner.v[k]) { oi = j; break; }
      if (oi >= limit) continue;
    }
    if (to_null.v[k]) { to_null.v[k]->type = nullptr; applied++; }
  }
  if (getenv("IFA_DBG_SLOTUSE"))
    {
      fprintf(stderr, "[slotuse] classes=%d applied=%d of %d\n", owners.n, applied, to_null.n);
      if (getenv("IFA_DBG_OWNER")) {
        int want = atoi(getenv("IFA_DBG_OWNER"));
        for (int j = 0; j < owners.n; j++)
          if (j >= want) {
            int cnt = 0;
            for (int k = 0; k < to_null_owner.n; k++) if (to_null_owner.v[k] == owners.v[j]) cnt++;
            fprintf(stderr, "[owner] %d: %s (kind=%d, %d slots)\n", j,
                    owners.v[j] && owners.v[j]->name ? owners.v[j]->name : "?",
                    owners.v[j] ? (int)owners.v[j]->type_kind : -1, cnt);
          }
      }
    }
  if (getenv("IFA_DBG_SLOTUSE")) fprintf(stderr, "[slotuse] ELIDED %ld slots (neither read nor written)\n", elided);
  cg_slot_use_cls.clear();
  cg_slot_use_idx.clear();
  cg_slot_use_rd.clear();
}



void cg_exported_funs(FA *fa, Vec<Fun *> &out) {
  // The entry point forwards to the clone the export's root edge enters
  // (after cloning, an EntrySet's `fun` is its clone). FA may have split the
  // function for the program's own calls: those clones stay internal. One
  // root edge enters one EntrySet, so there is exactly one.
  for (AEdge *e : fa->export_edges) {
    Fun *f = e->to->fun;
    if (!f->live)
      fail("exported function %s (%s): the clone its root edge enters is not live (ifa/issues/212)",
           f->sym->name ? f->sym->name : "?", f->sym->export_name);
    // No exception check: Fun::can_raise means "reaches a raise", handled or
    // not, so it cannot say whether one ESCAPES. The frontend that exports a
    // function catches everything in it (ifa/issues/212).
    out.add(f);
  }
}
