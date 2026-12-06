#include "ifadefs.h"

#include "prim.h"
#include "ast.h"
#include "builtin.h"
#include "if1.h"
#include "pnode.h"
#include "var.h"

Prim::Prim(int aindex, cchar *astring, cchar *aname, int anargs, int apos, int anrets, PrimType *aarg_types,
           PrimType *aret_types, int options) {
  index = aindex;
  raiser = 0;
  string = astring;
  name = aname;
  nargs = anargs;
  pos = apos;
  nrets = anrets;
  arg_types = aarg_types;
  ret_types = aret_types;
  nonfunctional = options & PRIM_NON_FUNCTIONAL;
}

Prim *prim_index_object_checked = 0;
Prim *prim_set_index_object_checked = 0;
Prim *prim_period_checked = 0;

static Prim *add_raiser_variant(Primitives *p, IF1 *if1, Prim *base, cchar *name, PrimType *arg_types) {
  Prim *v = new Prim(base->index, name, base->name, base->nargs - 1, base->pos, base->nrets, arg_types,
                     base->ret_types, base->nonfunctional ? PRIM_NON_FUNCTIONAL : 0);
  v->raiser = 1;
  cchar *n = if1->strings.put((char *)name);
  p->prims.add(v);
  p->prim_map[0][0].put(n, v);
  return v;
}

Primitives::Primitives(IF1 *if1) {
  prim_init(this, if1);
  static PrimType get_types[] = {PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY};
  static PrimType set_types[] = {PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY};
  prim_index_object_checked = add_raiser_variant(this, if1, prim_index_object, "index_object_checked", get_types);
  prim_set_index_object_checked =
      add_raiser_variant(this, if1, prim_set_index_object, "set_index_object_checked", set_types);
  // issues/219: an attribute read that may find the field unset. The
  // operator form `operator obj . name message raiser`: two operands more
  // than the read, so it is found by arity (prim_map[3]) where the read is
  // prim_map[1]. The raiser is applied, with the message, only for a
  // receiver whose class does not set the field at construction
  // (fa_prims.cc); codegen passes the message naming the receiver's class.
  static PrimType period_types[] = {PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY, PRIM_TYPE_ANY};
  prim_period_checked = add_raiser_variant(this, if1, prim_period, "period_checked", period_types);
  // Operand types are checked for nargs - 1 operands, the last repeated
  // for any after it (fa.cc add_send_edges_pnode): the read's own two
  // (receiver, selector), then the message and raiser checked as the
  // selector's type, ANY. So the read's nargs, not one fewer.
  prim_period_checked->nargs = prim_period->nargs;
  prim_map[3][1].put(if1->strings.put((char *)"."), prim_period_checked);
}

Prim *Primitives::find(int nargs, Sym *f, Sym *a1, Sym *a2) {
  Prim *prim = 0;
  if (f == sym_operator) {
    nargs = nargs - 3;
    if (nargs < 0) nargs = 0;
    if (a1->is_symbol)
      prim = prim_map[nargs][0].get(a1->name);
    else {
      assert(a2->is_symbol);
      prim = prim_map[nargs][1].get(a2->name);
    }
    assert(prim);
  } else if (f == sym_primitive) {
    assert(a1->is_symbol);
    prim = prim_map[0][0].get(a1->name);
    if (!prim) prim = prim_primitive;
  }
  return prim;
}

Prim *Primitives::find(Code *c) {
  if (c->kind != Code_SEND || c->rvals.n < 2) return 0;
  return find(c->rvals.n, c->rvals[0], c->rvals[1], c->rvals.n < 3 ? 0 : c->rvals[2]);
}

Prim *Primitives::find(PNode *p) {
  if (p->rvals.n < 2) return 0;
  return find(p->rvals.n, p->rvals[0]->sym, p->rvals[1]->sym, p->rvals.n < 3 ? 0 : p->rvals[2]->sym);
}

RegisteredPrim *prim_reg(cchar *name, PrimitiveTransferFunctionPtr ptr, PrimitiveCGPtr pcg,
                         PrimitiveLLVMCGPtr pllvm) {
  RegisteredPrim *p = new RegisteredPrim(ptr, pcg, pllvm);
  if1->primitives->registered_prims.put(name, p);
  return p;
}

RegisteredPrim *prim_get(cchar *name) { return if1->primitives->registered_prims.get(name); }
