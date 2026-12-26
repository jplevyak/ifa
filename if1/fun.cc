#include "ifadefs.h"

#include "fun.h"
#include "ast.h"
#include "fail.h"
#include "if1.h"
#include "pattern.h"
#include "pnode.h"
#include "var.h"

static int fun_id = 1;

void Fun::init_fun() {
  id = fun_id++;
  is_external = 0;
  is_generic = 0;
  is_varargs = 0;
  is_eager = 0;
  is_lazy = 0;
  nested_in = 0;
  clone_for_constants = 0;
  split_unique = 0;
  split_eager = 0;
  execution_frequency = 0.0;
  fa_collected = 0;
  promotion_cache = 0;
  coercion_cache = 0;
  generic_cache = 0;
  order_cache = 0;
  default_cache = 0;
  nmap = 0;
  vmap = 0;
  wraps = 0;
  forwards = 0;
  size = -1;
  live = 0;
  can_raise = 0;
  cg_string = 0;
  cg_structural_string = 0;
  llvm = 0;
}

static void build_uses(PNode *n, int flags = 0) {
  for (Var *v : n->rvals) v->uses.add(n);
  if (!(flags & FUN_COLLECT_VARS_NO_TVALS)) for (Var *v : n->tvals) v->uses.add(n);
  for (PNode *p : n->phi) build_uses(p);
  if (!(flags & FUN_COLLECT_VARS_NO_PHY)) for (PNode *p : n->phy) build_uses(p);
}

static void build_uses(Fun *f) {
  Vec<PNode *> nodes;
  f->collect_PNodes(nodes);
  for (PNode *p : nodes) build_uses(p);
}

Fun::Fun(Sym *asym, int build_flags) {
  sym = asym;
  asym->fun = this;
  ast = sym->ast;
  init_fun();
  if (ifa_verbose > 2) {
    if (asym->name)
      printf("function %s (%d:%d)\n", asym->name, id, asym->id);
    else
      printf("function %d\n", asym->id);
  }
  if (build_flags & FUN_BUILD_CFG)    build_cfg();
  if (build_flags & FUN_BUILD_SSU)    build_ssu();
  if (build_flags & FUN_BUILD_USES)   build_uses(this);
  if (build_flags & FUN_BUILD_AST)    setup_ast();
  if (build_flags & FUN_BUILD_CHECK)  check_invariants(this);
}

Fun::Fun(Sym *asym) : Fun(asym, FUN_BUILD_ALL) {}

Fun::Fun() {
  sym = NULL;
  init_fun();
}

int compar_funs(const void *ai, const void *aj) {
  int i = (*(Fun **)ai)->id;
  int j = (*(Fun **)aj)->id;
  return (i > j) ? 1 : ((i < j) ? -1 : 0);
}

void Fun::setup_ast() {
  Vec<PNode *> nodes;
  collect_PNodes(nodes);
  for (PNode *n : nodes) {
    if (n->code && n->code->ast) n->code->ast->pnodes.add(n);
  }
  nodes.clear();
}

void Fun::collect_PNodes(Vec<PNode *> &v) {
  Vec<PNode *> sv;
  if (!entry) return;
  v.add(exit);
  sv.set_add(exit);
  for (int i = 0; i < v.n; i++) for (PNode *p : v[i]->cfg_pred) if (p) if (sv.set_add(p)) v.add(p);
}

static void collect_Vars_PNode(PNode *n, Accum<Var *> &vars, int flags = 0) {
  for (Var *v : n->rvals) vars.add(v);
  for (Var *v : n->lvals) vars.add(v);
  if (!(flags & FUN_COLLECT_VARS_NO_TVALS)) for (Var *v : n->tvals) vars.add(v);
  for (PNode *p : n->phi) collect_Vars_PNode(p, vars);
  if (!(flags & FUN_COLLECT_VARS_NO_PHY)) for (PNode *p : n->phy) collect_Vars_PNode(p, vars);
}

void Fun::collect_Vars(Vec<Var *> &avars, Vec<PNode *> *nodes, int flags) {
  Vec<PNode *> sv, v;
  Accum<Var *> vars;
  if (!nodes)
    nodes = &v;
  else
    nodes->clear();
  if (!entry) return;
  nodes->add(exit);
  for (int i = 0; i < nodes->n; i++) {
    collect_Vars_PNode(nodes->v[i], vars, flags);
    for (PNode *p : nodes->v[i]->cfg_pred) if (sv.set_add(p)) nodes->add(p);
  }
  // ifa/issues/112 probe: separate the two candidates. `nodes` is the
  // CFG traversal (driven by cfg_pred order); `vars` is what
  // collect_Vars_PNode pulls out of each node, including phi/phy. If
  // nodes is stable and vars is not, the variance is inside the node,
  // not in the walk.
  static int dbg = -1;  // collect_Vars is hot; resolve the env once
  if (dbg < 0) dbg = getenv("IFA_DBG_BODIES") ? 1 : 0;
  if (dbg) {
    unsigned long hn = 1469598103934665603UL, hv = 1469598103934665603UL;
    for (PNode *p : *nodes) hn = (hn ^ (unsigned long)p->id) * 1099511628211UL;
    for (Var *v : vars.asvec) hv = (hv ^ (unsigned long)v->id) * 1099511628211UL;
    // SEQUENCE vs MULTISET: hv hashes the ids in order, hs hashes them
    // sorted. If hs matches across runs but hv does not, the same Vars
    // come out in a different ORDER. If hs differs too, the Var IDS
    // themselves differ and the cause is upstream, in creation order.
    Vec<Var *> sorted;
    for (Var *v : vars.asvec) if (v) sorted.add(v);
    qsort_by_id(sorted);
    unsigned long hs = 1469598103934665603UL;
    for (Var *v : sorted) hs = (hs ^ (unsigned long)v->id) * 1099511628211UL;
    // Hash the phi/phy ORDER within each node. rvals/lvals are fixed
    // Vecs and this caller may drop tvals, so if the node set and the
    // var multiset both match while the sequence does not, a permuted
    // `phi`/`phy` is the only thing left (ifa/112).
    unsigned long hp = 1469598103934665603UL;
    for (PNode *p : *nodes) {
      for (PNode *q : p->phi) hp = (hp ^ (unsigned long)q->id) * 1099511628211UL;
      for (PNode *q : p->phy) hp = (hp ^ ((unsigned long)q->id * 7)) * 1099511628211UL;
    }
    // Per-CATEGORY sequence hashes. nodes, phi order and the var
    // multiset all match at the first divergence, so exactly one of
    // these Vecs is being walked in a different order (ifa/112).
    unsigned long hr = 1469598103934665603UL, hl = 1469598103934665603UL;
    unsigned long ht = 1469598103934665603UL, hpv = 1469598103934665603UL;
    for (PNode *p : *nodes) {
      for (Var *v : p->rvals) if (v) hr = (hr ^ (unsigned long)v->id) * 1099511628211UL;
      for (Var *v : p->lvals) if (v) hl = (hl ^ (unsigned long)v->id) * 1099511628211UL;
      for (Var *v : p->tvals) if (v) ht = (ht ^ (unsigned long)v->id) * 1099511628211UL;
      for (PNode *q : p->phi) {
        for (Var *v : q->rvals) if (v) hpv = (hpv ^ (unsigned long)v->id) * 1099511628211UL;
        for (Var *v : q->lvals) if (v) hpv = (hpv ^ ((unsigned long)v->id * 3)) * 1099511628211UL;
      }
      for (PNode *q : p->phy) {
        for (Var *v : q->rvals) if (v) hpv = (hpv ^ ((unsigned long)v->id * 5)) * 1099511628211UL;
        for (Var *v : q->lvals) if (v) hpv = (hpv ^ ((unsigned long)v->id * 7)) * 1099511628211UL;
      }
    }
    fprintf(stderr, "CV nodes=%lx vars=%lx sorted=%lx n=%d phiord=%lx rv=%lx lv=%lx tv=%lx pv=%lx\n",
            hn, hv, hs, vars.asvec.n, hp, hr, hl, ht, hpv);
    // Drill-down: IFA_DBG_CV_NODES=<hn> dumps every node's rvals for the
    // call whose node-set hash matches, so two runs can be diffed to the
    // exact PNode whose rvals are permuted.
    static const char *want = getenv("IFA_DBG_CV_NODES");
    if (want && strtoul(want, nullptr, 16) == hn) {
      for (PNode *p : *nodes) {
        fprintf(stderr, "CVN pnode=%d kind=%d rvals=", p->id, p->code ? p->code->kind : -1);
        for (Var *v : p->rvals) fprintf(stderr, "%d,", v ? v->id : -1);
        fprintf(stderr, "\n");
      }
    }
  }
  for (MPosition *p : positional_arg_positions) vars.add(args.get(p));
  for (Var *v : rets) vars.add(v);
  avars.copy(vars.asvec);
}

static void copy_var(Var **av, Fun *f) {
  Var *v = *av;
  if (v->sym->nesting_depth == f->sym->nesting_depth + 1) {
    if (!(v = f->vmap->get(*av))) {
      v = (*av)->copy();
      f->vmap->put(*av, v);
    }
  } else if (v->sym->nesting_depth) {
    Var *vv = f->vmap->get(*av);
    if (vv) v = vv;
  }
  *av = v;
}

static PNode *copy_pnode(PNode *node, Fun *f) {
  PNode *n = new PNode();
  n->code = node->code;
  n->rvals.copy(node->rvals);
  n->lvals.copy(node->lvals);
  n->tvals.copy(node->tvals);
  n->cfg_succ.copy(node->cfg_succ);
  n->cfg_pred.copy(node->cfg_pred);
  n->phi.copy(node->phi);
  n->phy.copy(node->phy);
  n->prim = node->prim;
  for (int i = 0; i < n->rvals.n; i++) copy_var(&n->rvals[i], f);
  for (int i = 0; i < n->lvals.n; i++) copy_var(&n->lvals[i], f);
  for (int i = 0; i < n->tvals.n; i++) copy_var(&n->tvals[i], f);
  return n;
}

Fun *Fun::copy(int copy_ast, VarMap *var_map) {
  Fun *f = new Fun();
  f->sym = sym;
  f->fmap = new Map<Fun *, Fun *>;
  f->nmap = new Map<PNode *, PNode *>;
  f->vmap = var_map ? new VarMap(*var_map) : new VarMap();
  f->wraps = wraps;
  f->forwards = forwards;

  Vec<PNode *> nodes;

  collect_Vars(fa_all_Vars, &fa_all_PNodes);
  for (PNode *n : fa_all_PNodes) {
    PNode *p = copy_pnode(n, f);
    nodes.add(p);
    f->nmap->put(n, p);
    for (int i = 0; i < n->phi.n; i++) {
      PNode *nn = n->phi[i];
      PNode *pp = copy_pnode(nn, f);
      nodes.add(pp);
      f->nmap->put(nn, pp);
      p->phi[i] = pp;
    }
    for (int i = 0; i < n->phy.n; i++) {
      PNode *nn = n->phy[i];
      PNode *pp = copy_pnode(nn, f);
      nodes.add(pp);
      f->nmap->put(nn, pp);
      p->phy[i] = pp;
    }
  }
  for (PNode *n : nodes) {
    for (int i = 0; i < n->cfg_succ.n; i++) n->cfg_succ[i] = f->nmap->get(n->cfg_succ.v[i]);
    for (int i = 0; i < n->cfg_pred.n; i++) n->cfg_pred[i] = f->nmap->get(n->cfg_pred.v[i]);
  }
  f->arg_syms.copy(arg_syms);
  f->arg_positions.copy(arg_positions);
  f->positional_arg_positions.copy(positional_arg_positions);
  for (MPosition *p : f->positional_arg_positions) {
    Var *v = args.get(p);
    copy_var(&v, f);
    f->args.put(p, v);
  }
  f->rets.copy(rets);
  for (int i = 0; i < f->rets.n; i++) copy_var(&f->rets[i], f);
  for (int i = 0; i < f->vmap->n; i++)
    if (f->vmap->v[i].key) {
      f->vmap->v[i].value->def = f->nmap->get(f->vmap->v[i].value->def);
      for (int j = 0; j < f->vmap->v[i].value->uses.n; j++)
        f->vmap->v[i].value->uses[j] = f->nmap->get(f->vmap->v[i].value->uses[j]);
    }
  f->fa_all_PNodes.copy(fa_all_PNodes);
  for (int i = 0; i < f->fa_all_PNodes.n; i++) f->fa_all_PNodes[i] = f->nmap->get(f->fa_all_PNodes.v[i]);
  f->fa_all_Vars.copy(fa_all_Vars);
  for (int i = 0; i < f->fa_all_Vars.n; i++) {
    Var *v = f->vmap->get(f->fa_all_Vars[i]);
    if (v) f->fa_all_Vars[i] = v;
  }
  f->entry = f->nmap->get(entry);
  f->exit = f->nmap->get(exit);
  f->ess.copy(ess);
  ASTCopyContext context;
  context.nmap = f->nmap;
  context.vmap = f->vmap;
  context.fmap = f->fmap;
  context.fmap->put(this, f);
  f->ast = (ast && copy_ast) ? ast->copy_tree(&context) : 0;
  if1_write_log();
  return f;
}

void Fun::calls_funs(Vec<Fun *> &calls_funs) {
  calls_funs.clear();
  Vec<Vec<Fun *> *> calls_funs_vecs;
  calls.get_values(calls_funs_vecs);
  for (int i = 0; i < calls_funs_vecs.n; i++) calls_funs.set_union(*calls_funs_vecs[i]);
  calls_funs.set_to_vec();
}

void Fun::called_by_funs(Vec<Fun *> &called_by) {
  called_by.clear();
  for (CallPoint *c : called) called_by.set_add(c->fun);
  called_by.set_to_vec();
}

cchar *Fun::pathname() {
  if (ast) return ast->pathname();
  return "<unknown>";
}

cchar *Fun::filename() {
  cchar *fn = pathname();
  cchar *r = strrchr(fn, '/');
  if (r)
    return r + 1;
  else
    return fn;
}

int Fun::line() { return ast ? ast->line() : 0; }

int Fun::source_line() { return ast ? ast->source_line() : 0; }

void rebuild_cfg_pred_index(Fun *f) {
  for (PNode *n : f->fa_all_PNodes) {
    n->cfg_pred_index.clear();
    for (int i = 0; i < n->cfg_pred.n; i++) n->cfg_pred_index.put(n->cfg_pred[i], i);
  }
}

void check_invariants(Fun *f) {
#ifdef DEBUG
  // ifa/204 row 1. Both closures index the Vec: a range-for over a Vec
  // that grows inside the loop stops at the end it saw on entry, so the
  // backward walk used to stop one hop from exit and the check fired on
  // straight-line code -- unnoticed only because it was compiled out
  // (`#ifndef DEBUG` in a build that always defines DEBUG).
  if (!f->entry) return;
  Accum<PNode *> nodes;
  nodes.add(f->exit);
  for (int i = 0; i < nodes.asvec.n; i++)
    for (PNode *n : nodes.asvec[i]->cfg_pred) nodes.add(n);
  Accum<PNode *> forward_nodes;
  forward_nodes.add(f->entry);
  for (int i = 0; i < forward_nodes.asvec.n; i++)
    for (PNode *n : forward_nodes.asvec[i]->cfg_succ) forward_nodes.add(n);
  Accum<PNode *> *walks[2] = {&nodes, &forward_nodes};
  for (Accum<PNode *> *a : walks)
    for (PNode *p : a->asvec) {
      for (PNode *n : p->cfg_pred) assert(n->cfg_succ.in(p));
      for (PNode *n : p->cfg_succ) assert(n->cfg_pred.in(p));
    }
  if (nodes.asset.some_disjunction(forward_nodes.asset)) {
    fprintf(stderr, "check_invariants: %s: the nodes reachable from entry and the nodes reaching exit differ\n",
            f->sym && f->sym->name ? f->sym->name : "?");
    for (PNode *p : nodes.asvec)
      if (!forward_nodes.asset.set_in(p)) fprintf(stderr, "  reaches exit, unreachable from entry: PNode %d\n", p->id);
    for (PNode *p : forward_nodes.asvec)
      if (!nodes.asset.set_in(p)) fprintf(stderr, "  reachable from entry, never reaches exit: PNode %d\n", p->id);
    assert(!"check_invariants: CFG node universe");
  }
#endif
}
