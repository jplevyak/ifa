#include "inline.h"
#include "clone.h"
#include <string>
#include "codegen_common.h"
#include "fa.h"
#include "fun.h"
#include "if1.h"
#include "ifadefs.h"
#include "loop.h"
#include "pattern.h"
#include "pdb.h"
#include "pnode.h"
#include "prim.h"

#define LOOP_FREQUENCY 10.0

// ---------------------------------------------------------------------------
// Inline-event sidecar
// ---------------------------------------------------------------------------

static bool inline_events_enabled = false;
static Vec<InlineEvent *> inline_events_storage;

void inline_events_enable() { inline_events_enabled = true; }
void inline_events_disable() { inline_events_enabled = false; }
void inline_events_reset() { inline_events_storage.clear(); }
const Vec<InlineEvent *> &inline_events_get() { return inline_events_storage; }

// ifa/issues/112: count/hash inlining DECISIONS independently of
// inline_events_enabled, which is false in production -- so
// inline_events_storage cannot be used to observe what actually fired.
static unsigned long dbg_inl_hash = 1469598103934665603UL;
static int dbg_inl_n = 0;
static void dbg_note_inline(int k, Fun *caller, PNode *pnode, Fun *callee) {
  static int on = -1;
  if (on < 0) on = getenv("IFA_DBG_BODIES") ? 1 : 0;
  if (!on) return;
  ++dbg_inl_n;
#define M(x) (dbg_inl_hash = (dbg_inl_hash ^ (unsigned long)(x)) * 1099511628211UL)
  M(k); M(caller ? caller->id : 0); M(pnode ? pnode->id : 0); M(callee ? callee->id : 0);
#undef M
}

// Inlines applied so far, counted whether or not the sidecar is on.
// simple_inlining's fixed-point loop tests THIS: it used to test
// inline_events_storage.n, which only grows with events enabled, so in
// production the loop always stopped after one pass while every run with
// the sidecar on (ifa-test's inline phase, pyc --html/--dump-json) ran up
// to four -- telemetry changed the generated code.
static int inline_n_applied = 0;

static void record_inline_event(InlineEventKind k, Fun *caller, PNode *pnode, Fun *callee) {
  ++inline_n_applied;
  if (!inline_events_enabled) return;
  InlineEvent *e = new InlineEvent;
  e->kind = k;
  e->caller = caller;
  e->pnode = pnode;
  e->callee = callee;
  inline_events_storage.add(e);
}

static void dfs_order(Fun *f, Vec<Fun *> &funs, Vec<Fun *> &fset) {
  if (!fset.set_add(f)) return;
  funs.add(f);
  Vec<Fun *> calls_funs;
  f->calls_funs(calls_funs);
  for (Fun *ff : calls_funs) dfs_order(ff, funs, fset);
}

static void local_loop_frequency_estimation(LoopNode *l, float f) {
  for (LoopNode *n : l->children) {
    if (n->node)
      ((PNode *)n->node)->execution_frequency = f;
    else
      local_loop_frequency_estimation(n, f * LOOP_FREQUENCY);
  }
}

static void local_frequency_estimation(Fun *f) {
  if (f->loops->loops) local_loop_frequency_estimation(f->loops->loops, LOOP_FREQUENCY);
  Vec<PNode *> nodes;
  f->collect_PNodes(nodes);
  for (PNode *n : nodes) if (n->execution_frequency < 1.0) n->execution_frequency = 1.0;
}

static void global_loop_frequency_estimation(LoopNode *l, float f) {
  for (LoopNode *n : l->children) {
    assert(n != l);
    if (n->node)
      ((Fun *)n->node)->execution_frequency = f;
    else
      global_loop_frequency_estimation(n, f * LOOP_FREQUENCY);
  }
}

static void global_frequency_estimation(FA *fa) {
  if (fa->pdb->loops->loops) global_loop_frequency_estimation(fa->pdb->loops->loops, LOOP_FREQUENCY);
  for (Fun *f : fa->funs) if (f->execution_frequency < 1.0) f->execution_frequency = 1.0;
  Vec<Fun *> funs, fset;
  dfs_order(fa->pdb->if1->top->fun, funs, fset);
  // propagate down the call tree
  for (Fun *f : funs) {
    float freq = f->execution_frequency;
    Vec<PNode *> nodes;
    f->collect_PNodes(nodes);
    for (PNode *n : nodes) n->execution_frequency *= freq;
    f->execution_frequency = 0;
    for (CallPoint *c : f->called) {
      // dfs_order walks the CALL GRAPH from top, but loop_node is only
      // assigned to the funs find_all_loops covers, so a fun reachable
      // here without one derefs null. Same family as the Dom guard in
      // optimize/dom.cc, and surfaced the same way -- more contours
      // reach more funs (ifa/issues/055). Frequency estimation only
      // feeds inlining heuristics, so skipping an unknown ancestry
      // relation costs precision in the estimate, never correctness.
      if (c->fun != f && f->loop_node && c->fun && c->fun->loop_node &&
          f->loop_node->dfs_ancestor(c->fun->loop_node))
        f->execution_frequency += freq * c->pnode->execution_frequency;
    }
    if (f->execution_frequency < 1.0) f->execution_frequency = 1.0;
  }
}

int frequency_estimation(FA *fa) {
  find_all_loops(fa);
  for (Fun *f : fa->funs) local_frequency_estimation(f);
  global_frequency_estimation(fa);
  return 0;
}

static int is_closure_create(PNode *n) {
  // n->lvals can be empty for 0-result primitive sends and the Var's
  // type can be unset for vars no analysis path touched — both happen
  // legitimately for synthetic test-harness primitives. Treat either
  // as "not a closure create".
  if (n->lvals.n == 0) return 0;
  if (!n->lvals[0]->type) return 0;
  return (n->lvals[0]->type->type_kind == Type_FUN && n->creates);
}

static int is_period_prim(PNode *n) { return (n->prim && n->prim->index == P_prim_period); }

static int is_closure_call(PNode *n) {
  if (n->code->kind != Code_SEND) return 0;
  Sym *t = n->rvals[0]->type;
  if (!t || t->type_kind != Type_FUN || t->fun) return 0;
  if (!t->has.n && !bound_site_marker_type(t)) return 0;  // ifa/221: a marker has no fields
  return 1;
}

static int is_simple_closure_create(PNode *n, bool verify_other = true);

static PNode *simple_closure_call(PNode *n, bool verify_other = true) {
  if (!is_closure_call(n)) return 0;
  // issues/002: a closure passed in as a formal argument (rather than
  // created earlier in this same function's body) can be the very
  // first PNode of the function -- cfg_pred is legitimately empty at
  // function entry. Walking backward through a MOVE chain looking for
  // the closure's local creation site doesn't apply here; there's no
  // local creation site to find, so bail (not a "simple" closure call
  // eligible for this inlining, just an ordinary escaped one).
  if (!n->cfg_pred.n) return 0;
  PNode *p = n->cfg_pred[0];
  Var *v = n->rvals[0];
  while (p->code->kind == Code_MOVE && v == p->lvals[0]) {
    if (!p->cfg_pred.n) return 0;
    v = p->rvals[0];
    p = p->cfg_pred[0];
  }
  if (!is_closure_create(p) || p->lvals[0] != v) return 0;
  if (verify_other && !is_simple_closure_create(p, false)) return 0;
  return p;
}

static int is_simple_closure_create(PNode *n, bool verify_other) {
  if (!is_closure_create(n)) return 0;
  PNode *s = n->cfg_succ[0];
  Var *v = n->lvals[0];
  if (n->lvals[0]->uses.n != 1 || n->lvals[0]->uses[0] != s) return 0;
  while (s->code->kind == Code_MOVE && s->rvals[0] == v) {
    v = s->lvals[0];
    PNode *next = s->cfg_succ[0];
    // Every Var the closure is moved through must also have exactly one use,
    // the next step of the chain. INLINE_CLOSURE kills this create; if the
    // closure reaches a second call (`let f = fn(x) => x + s in f(1) + f(2)`,
    // where `f` is used twice), that call would be left reading a closure that
    // is never built, and pass too few arguments to its target.
    if (v->uses.n != 1 || v->uses[0] != next) return 0;
    s = next;
  }
  if (verify_other && !simple_closure_call(s, false)) return 0;
  return 1;
}

// The successor a folded IF takes, or -1.
static int const_if_successor(PNode *n) {
  if (n->code->kind != Code_IF || !n->rvals.n || !n->rvals[0]) return -1;
  Sym *c = n->rvals[0]->sym;
  return c == sym_true ? 0 : c == sym_false ? 1 : -1;
}

// The Var `v` is a plain copy of, or nullptr: through a PHY, and through a
// PHI only one live edge reaches, the merge after a folded branch.
static Var *copied_from(Var *v) {
  PNode *d = v->def;
  if (!d || !d->code) return nullptr;
  for (PNode *p : d->phi)
    if (p->lvals.n && p->lvals[0] == v) {
      int live = -1;
      for (PNode *q : d->cfg_pred) {
        if (!q || !q->fa_live) continue;
        int only = q->code ? const_if_successor(q) : -1;
        if (only >= 0 && q->cfg_succ[only] != d) continue;
        if (live >= 0) return nullptr;
        live = d->cfg_pred_index.get(q);
      }
      return live >= 0 && live < p->rvals.n ? p->rvals[live] : nullptr;
    }
  for (PNode *p : d->phy)
    if (p->lvals.in(v)) return p->rvals[0];
  return d->code->kind == Code_MOVE ? d->rvals[0] : nullptr;
}

static Var *first_var(Var *v) {
  while (Var *x = copied_from(v)) v = x;
  return v;
}

// issues/218: the raiser operand of a raiser primitive -- its last rval, a
// function named directly (`__pyc_list_index_error__`). It is not read at
// run time (codegen calls the send's resolved target), so it moves to the
// call site unchanged, like a constant.
static bool is_raiser_rval(PNode *s, Var *v) {
  if (!s->prim || !s->prim->raiser || !s->rvals.n || s->rvals[s->rvals.n - 1] != v) return false;
  Sym *fs = first_var(v)->sym;
  return fs && fs->is_fun;
}

static Var *new_live_Var(Sym *s) {
  Var *v = new Var(s);
  v->type = s->type;
  v->live = 1;
  return v;
}

static void sub_constants(PNode *p) {
  // issues/022: an `await`'s operand must keep its REAL Var identity
  // -- the one whose `.def` still points back at the call that
  // constructed the awaited coroutine -- even when its abstract
  // value is provably constant. Every other send is safe to
  // substitute here because "the value" and "the effect" are the
  // same thing for a pure operation; for `await`, running the
  // awaited coroutine's body IS the effect, and swapping in a bare
  // constant Var (no `.def`, never touched by FA's own avars/backward
  // graph -- see codegen_common.cc's virtual_cg_is_const_folded_send)
  // orphans the real call from the only thing that would ever drive
  // it, silently skipping the coroutine's body -- including any of
  // its own side effects -- entirely.
  if (p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_await) {
    for (PNode *n : p->phi) sub_constants(n);
    for (PNode *n : p->phy) sub_constants(n);
    return;
  }
  Vec<Var *> rvals;
  rvals.move(p->rvals);
  for (Var *v : rvals) {
    if (Sym *c = get_constant(v))
      p->rvals.add(new_live_Var(c));
    else
      p->rvals.add(v);
  }
  for (PNode *n : p->phi) sub_constants(n);
  for (PNode *n : p->phy) sub_constants(n);
}

static int reaching_def(Var *v, PNode *p) {
  Accum<Var *> vars;
  vars.add(v);
  // Must use index-based loop: vars.add() inside the loop appends to vars.asvec,
  // growing the worklist. Range-for captures end once and misses new elements;
  // it also produces dangling iterators if asvec reallocates its buffer.
  for (int i = 0; i < vars.asvec.n; i++) {
    Var *v = vars.asvec.v[i];
    if (v->def == p) return 1;
    if (Var *x = copied_from(v)) vars.add(x);
  }
  return 0;
}

static int reaching_var(Var *v, Var *vv) {
  Accum<Var *> vars;
  vars.add(v);
  // Must use index-based loop: vars.add() inside the loop appends to vars.asvec,
  // growing the worklist. Range-for captures end once and misses new elements;
  // it also produces dangling iterators if asvec reallocates its buffer.
  for (int i = 0; i < vars.asvec.n; i++) {
    Var *v = vars.asvec.v[i];
    if (v == vv) return 1;
    if (Var *x = copied_from(v)) vars.add(x);
  }
  return 0;
}

// check_invariants walks the whole function, and it ran before and after
// every splice. A function with n inlined sites paid O(n) for each, and each
// walk allocates its two node sets, so most of the time was collections:
// 67 s of othello3's compile. So the splices mark the function, and it is
// checked once when its sites are done (inline_check_flush). The check
// still fails on a broken CFG; IFA_DBG_INLINE_CHECK=1 restores the per-splice
// check, which says WHICH splice broke it.
static Fun *inline_check_pending = nullptr;
static void inline_check_flush() {
  if (inline_check_pending) check_invariants(inline_check_pending);
  inline_check_pending = nullptr;
}
static void inline_check(Fun *f) {
  static int eager = -1;
  if (eager < 0) eager = getenv("IFA_DBG_INLINE_CHECK") ? atoi(getenv("IFA_DBG_INLINE_CHECK")) : 0;
  if (eager) return check_invariants(f);
  if (inline_check_pending != f) inline_check_flush();
  inline_check_pending = f;
}

static void insert_move_before(Fun *f, PNode *p, Var *rhs, Var *lhs) {
  inline_check(f);
  // ifa/204 row 2: the splice below rewires every pred of `p` to the new
  // MOVE and leaves `p` with exactly one. At a join that would leave `p`'s
  // phi rvals sized to the old pred count. The callers insert before a SEND,
  // never before a LABEL join, so state that instead of relying on it.
  assert(p->cfg_pred.n == 1 || p == f->entry);
  assert(!p->phi.n);
  PNode *n = new PNode(new Code(Code_MOVE));
  for (PNode *x : p->cfg_pred) x->cfg_succ[x->cfg_succ.index(p)] = n;
  n->cfg_pred.copy(p->cfg_pred);
  if (f->entry == p) {
    f->entry = n;
    p->cfg_pred.add(n);
  } else {
    p->cfg_pred[0] = n;
    p->cfg_pred.n = 1;
  }
  n->cfg_succ.add(p);
  n->lvals.add(lhs);
  n->rvals.add(rhs);
  n->live = 1;
  n->fa_live = 1;
  inline_check(f);
}

// The constant an rval stands for, if any. A literal keeps its Sym in
// Var::constant, but sub_constants() replaces a provably-constant rval
// with new_live_Var(c) -- a Var whose SYM is the constant (or symbol) and
// whose `constant` is null. The single-send matcher already accepts both
// forms (`v->sym->is_constant || v->sym->is_symbol`); the substitution
// must too, or a body that has been through sub_constants (every body
// after the first inlining pass) reaches the formal lookup with a symbol
// such as `__operator` and asserts.
static Sym *inline_rval_constant(Var *v) {
  if (v->constant) return v->constant;
  if (v->sym && (v->sym->is_constant || v->sym->is_symbol)) return v->sym;
  return nullptr;
}

// The call `p` now does what the callee's `s` did: it reports where `s` is
// (a run-time error in the inlined primitive names the callee's line, not
// the call's). The Code is copied: clones of the caller may share it.
static void inline_take_loc(PNode *p, PNode *s) {
  if (!p->code || !s->code || !s->code->ast || p->code->ast == s->code->ast) return;
  p->code = new Code(*p->code);
  p->code->ast = s->code->ast;
}

static void inline_single_pnode(Fun *f, PNode *p, Fun *fn, PNode *s) {
  // Pre-check: bail if any (callsite arg, formal) pair both
  // have Type_SUM.  The substitution loop below needs ONE
  // side to be concrete to pick the new var's type — when
  // both are SUM, neither has a unique projection.  An
  // earlier `assert(v->type->type_kind != Type_SUM)` here
  // crashed pyc on the fib-heap consolidate pattern (step 5
  // of issue 028) where a method passes a union-typed
  // receiver through a call into another union-returning
  // method.  Skipping the inline keeps the call as a real
  // dispatch — slightly slower but correct.
  for (Var *v : s->rvals) {
    if (inline_rval_constant(v) || is_raiser_rval(s, v)) continue;
    Sym *fs = first_var(v)->sym;
    int i = fn->sym->has.index(fs);
    if (i < 0) return;  // not a formal: nothing at the call site to substitute
    // issues/002: `i` is a formal-position index into fn's declared
    // has[] list, but the call site `p`'s own rvals aren't guaranteed
    // to align 1:1 with it -- an escaped-closure call site can have a
    // different rval count/shape than a plain direct call. When `i`
    // runs past p->rvals, this substitution's alignment assumption
    // doesn't hold for this call site; bail, mirroring the Type_SUM
    // bail-out below (leaves the call as a real, uninlined dispatch).
    if (i >= p->rvals.n) return;
    if (inline_rval_constant(p->rvals[i])) continue;
    if (p->rvals[i]->type == v->type) continue;
    if (!p->rvals[i]->type || !v->type) return;
    if (p->rvals[i]->type->type_kind == Type_SUM &&
        v->type->type_kind == Type_SUM) return;
  }
  Vec<Var *> rvals;
  rvals.move(p->rvals);
  p->prim = s->prim;
  inline_take_loc(p, s);
  f->calls.put(p, fn->calls.get(s));
  for (Var *v : s->rvals) {
    if (Sym *c = inline_rval_constant(v)) {
      p->rvals.add(new_live_Var(c));
      continue;
    }
    if (is_raiser_rval(s, v)) {
      p->rvals.add(first_var(v));
      continue;
    }
    Sym *fs = first_var(v)->sym;
    int i = fn->sym->has.index(fs);
    assert(i >= 0);  // the pre-check returned on any non-formal
    if (Sym *c = inline_rval_constant(rvals[i])) {
      p->rvals.add(new_live_Var(c));
      continue;
    }
    if (rvals[i]->type == v->type) {
      p->rvals.add(rvals[i]);
    } else {
      Var *vv = new_live_Var(rvals[i]->sym);
      if (rvals[i]->type->type_kind != Type_SUM) {
        vv->type = rvals[i]->type;
        vv->avars = rvals[i]->avars;
      } else {
        // The pre-check above guarantees v->type is NOT SUM
        // here (if both were SUM, we returned early).
        vv->type = v->type;
        vv->avars = v->avars;
      }
      insert_move_before(f, p, rvals[i], vv);
      p->rvals.add(vv);
    }
  }
  inline_check(f);
}

// ifa/121: the send is gone, so is its call. Its `f->calls` entry used to
// survive, and mark_live_funs (which follows `calls` at every live node)
// kept the identity callee live: every backend emitted it, named nowhere
// (`str.__str__`, every `__iter__` returning self). inline_single_pnode and
// inline_prim_chain already replace the entry with the inlined node's own.
static void convert_to_move(Fun *f, PNode *p, int i) {
  f->calls.put(p, nullptr);
  p->code = new Code(*p->code);
  p->code->kind = Code_MOVE;
  p->rvals[0] = p->rvals[i];
  p->rvals.n = 1;
}

// Control flow that leaves a body straight-line: a label, a goto, or an IF
// whose condition folded to a constant (`if isinstance(x, object): return ..`
// in `int.__add__`). With no other branch, a body that can return
// (`fun_can_return`, which both matchers ask) runs its live sends once, in
// order.
static bool is_straight_control(PNode *n) {
  return n->code->kind == Code_LABEL || n->code->kind == Code_GOTO || const_if_successor(n) >= 0;
}

// The nodes `f` runs from entry to exit, in execution order; false when a
// branch leaves the order open. `fa_all_PNodes` is not in execution order:
// collect_Vars rebuilds it backwards from the exit after each inlining pass,
// and a chain read from it ran its sends in reverse (issues/248).
static bool straight_line_body(Fun *f, Vec<PNode *> &body) {
  Vec<PNode *> seen;
  for (PNode *n = f->entry; n;) {
    if (!seen.set_add(n)) return false;  // a loop
    body.add(n);
    if (n == f->exit) return true;
    int taken = n->code ? const_if_successor(n) : -1;
    if (taken < 0) {
      if (n->cfg_succ.n != 1) return false;
      taken = 0;
    }
    n = n->cfg_succ[taken];
  }
  return false;
}

// ---------------------------------------------------------------------------
// Chain-aware matcher (issue 006 / Gap B): match a straight-line
// sequence of >=2 primitive SENDs feeding a single reply. Each chain
// element reads only formals, constants, or earlier chain lvals.
// Returns the chain Vec on match, nullptr otherwise.
// ---------------------------------------------------------------------------
static Vec<PNode *> *match_prim_chain(Fun *f) {
  Vec<PNode *> chain, body;
  if (!straight_line_body(f, body)) return nullptr;
  PNode *reply = nullptr;
  for (PNode *n : body) {
    if (!n->code || !n->live || !n->fa_live) continue;
    if (n->code->kind == Code_MOVE || n->code->kind == Code_NOP) continue;
    if (is_straight_control(n)) continue;
    if (n->prim == prim_reply) {
      if (reply) return nullptr;  // multiple replies
      reply = n;
      continue;
    }
    if (n->code->kind == Code_SEND && is_closure_create(n)) continue;
    if (n->code->kind != Code_SEND) return nullptr;  // a real branch, etc.
    if (!n->prim || f->calls.get(n)) return nullptr;  // closure-call (Gap C)
    chain.add(n);
  }
  if (chain.n < 2) return nullptr;  // single SEND is handled by the existing matcher

  // Each chain SEND's rvals must reach: a formal of fn, a constant, or
  // an earlier chain element's lval. No reads from later sends or globals.
  for (int i = 0; i < chain.n; i++) {
    PNode *n = chain[i];
    for (Var *v : n->rvals) {
      Sym *fs = first_var(v)->sym;
      if (fs && f->sym->has.index(fs) >= 0) continue;  // formal
      if (v->sym->is_constant || v->sym->is_symbol) continue;
      // Otherwise must reach an earlier chain element's lval.
      bool ok = false;
      for (int j = 0; j < i && !ok; j++) {
        for (Var *lv : chain[j]->lvals) {
          if (reaching_var(v, lv->sym->var)) { ok = true; break; }
        }
      }
      if (!ok) return nullptr;
    }
  }
  // ifa/issues/049: a function that can only raise is not a chain whose
  // last value is the result; inlining it would drop the raise. Same rule
  // as the single_send matcher.
  if (!fun_can_return(f)) return nullptr;
  // If a reply is present, it must read the last chain element's lval.
  // (Bodies without an explicit reply are accepted; matches the
  // single_send matcher convention — the call site's lval determines
  // where the result goes.)
  if (reply) {
    if (reply->rvals.n < 1) return nullptr;
    Var *retv = reply->rvals[reply->rvals.n - 1];
    PNode *last = chain[chain.n - 1];
    bool reply_ok = false;
    for (Var *lv : last->lvals) {
      if (reaching_var(retv, lv->sym->var)) { reply_ok = true; break; }
    }
    if (!reply_ok) return nullptr;
  }

  Vec<PNode *> *result = new Vec<PNode *>;
  result->move(chain);
  return result;
}

// ifa/issues/046: can inline_prim_chain's formal substitution retype
// every mismatched actual? The coercion MOVE needs at least one side
// CONCRETE -- when both the actual's and the formal's types are
// Type_SUM there is no retype target, and the old code ASSERTED mid-
// mutation (compiler abort on any Optional[list-of-self] field chain,
// e.g. `node.args` unions reaching a chained prim body). Checked
// BEFORE splicing so the call site is simply left as a plain call
// (codegen handles those fine) instead of half-rewritten.
static bool prim_chain_substitution_safe(Fun *fn, PNode *p, Vec<PNode *> *chain) {
  for (int i = 0; i < chain->n; i++) {
    for (Var *v : chain->v[i]->rvals) {
      if (inline_rval_constant(v)) continue;
      Sym *fs = first_var(v)->sym;
      int formal_idx = (fs ? fn->sym->has.index(fs) : -1);
      if (formal_idx < 0 || formal_idx >= p->rvals.n) continue;
      Var *actual = p->rvals[formal_idx];
      if (!actual || inline_rval_constant(actual)) continue;
      if (actual->type == v->type) continue;
      if (actual->type && v->type && actual->type->type_kind == Type_SUM && v->type->type_kind == Type_SUM)
        return false;
    }
  }
  return true;
}

// Splice a chain wrapper at the call site `p` (in caller `f`, callee
// `fn`). chain[0] re-uses `p`; chain[1..N-1] are inserted as new PNodes
// linked into `p->cfg_succ`. Intermediate lvals get fresh Vars in the
// caller's namespace; the final chain element writes to `p`'s original
// lval. Formal references substitute caller-supplied actuals (with
// type-coercion MOVEs as needed, same as inline_single_pnode).
static void inline_prim_chain(Fun *f, PNode *p, Fun *fn, Vec<PNode *> *chain) {
  // Save call-site state.
  Vec<Var *> actuals;
  actuals.move(p->rvals);
  Var *call_site_lval = p->lvals.n ? p->lvals[0] : nullptr;

  // Allocate fresh intermediate Vars for chain[0..N-2]; chain[N-1]
  // writes to the call site's original lval.
  Vec<Var *> intermediates;
  for (int i = 0; i < chain->n; i++) {
    if (i == chain->n - 1) {
      intermediates.add(call_site_lval);
    } else {
      Var *body_lval = chain->v[i]->lvals[0];
      Var *fresh = new_live_Var(body_lval->sym);
      fresh->type = body_lval->type;
      fresh->avars = body_lval->avars;
      // A result nothing reads stays dead: it may have no C value at all
      // (`_CG_writeln()` returns void).
      fresh->live = body_lval->live;
      intermediates.add(fresh);
    }
  }

  // Substitute one chain element's rvals into the destination PNode.
  auto subst_rvals = [&](PNode *dst, PNode *src, int src_index) {
    dst->rvals.clear();
    for (Var *v : src->rvals) {
      if (Sym *c = inline_rval_constant(v)) { dst->rvals.add(new_live_Var(c)); continue; }
      Sym *fs = first_var(v)->sym;
      int formal_idx = (fs ? fn->sym->has.index(fs) : -1);
      if (formal_idx >= 0) {
        Var *actual = actuals[formal_idx];
        if (Sym *c = inline_rval_constant(actual)) {
          dst->rvals.add(new_live_Var(c));
        } else if (actual->type == v->type) {
          dst->rvals.add(actual);
        } else {
          // Type coercion: insert a MOVE that retypes the actual.
          Var *vv = new_live_Var(actual->sym);
          if (actual->type->type_kind != Type_SUM) {
            vv->type = actual->type;
            vv->avars = actual->avars;
          } else {
            assert(v->type->type_kind != Type_SUM);
            vv->type = v->type;
            vv->avars = v->avars;
          }
          insert_move_before(f, dst, actual, vv);
          dst->rvals.add(vv);
        }
        continue;
      }
      // Otherwise must reach an earlier chain element's lval.
      bool resolved = false;
      for (int j = 0; j < src_index && !resolved; j++) {
        for (Var *lv : chain->v[j]->lvals) {
          if (reaching_var(v, lv->sym->var)) {
            dst->rvals.add(intermediates[j]);
            resolved = true;
            break;
          }
        }
      }
      assert(resolved);
    }
  };

  // chain[0]: reuse `p`.
  p->prim = chain->v[0]->prim;
  inline_take_loc(p, chain->v[0]);
  f->calls.put(p, fn->calls.get(chain->v[0]));
  p->lvals.clear();
  if (intermediates[0]) p->lvals.add(intermediates[0]);
  subst_rvals(p, chain->v[0], 0);

  // chain[1..N-1]: insert new PNodes between p and p's original succ.
  PNode *prev = p;
  for (int i = 1; i < chain->n; i++) {
    PNode *n = new PNode(new Code(Code_SEND));
    n->prim = chain->v[i]->prim;
    if (chain->v[i]->code) n->code->ast = chain->v[i]->code->ast;
    f->calls.put(n, fn->calls.get(chain->v[i]));
    if (intermediates[i]) n->lvals.add(intermediates[i]);
    // CFG insertion: n takes prev's successors; prev now points only at n.
    Vec<PNode *> old_succ;
    old_succ.copy(prev->cfg_succ);
    for (PNode *s : old_succ) {
      s->cfg_pred[s->cfg_pred.index(prev)] = n;
      n->cfg_succ.add(s);
    }
    prev->cfg_succ.clear();
    prev->cfg_succ.add(n);
    n->cfg_pred.add(prev);
    n->live = 1;
    n->fa_live = 1;
    subst_rvals(n, chain->v[i], i);
    prev = n;
  }
  inline_check(f);
}

// pyc issues/250: an attribute read that binds a function VALUE to the
// receiver: a class attribute holding an instance that carries captured
// variables. The function is not the one the selector names; it is what the
// receiver's slot holds. So the read becomes two sends: the slot's load, and
// a partial application of the loaded value to the receiver, which the
// closure rewrite below and codegen treat like any other.
static void split_bound_value_reads(Fun *f) {
  Vec<PNode *> reads;
  for (PNode *p : f->fa_all_PNodes)
    if (p->live && p->fa_live && p->code && p->code->kind == Code_SEND && is_period_prim(p) && is_closure_create(p) &&
        p->lvals[0]->live) {
      Sym *t = p->lvals[0]->type;
      Sym *fn = t->has.n == 2 && t->has[0] ? t->has[0]->type : nullptr;
      if (fn && fn->is_closure_class) reads.add(p);
    }
  for (PNode *p : reads) {
    inline_check(f);
    Sym *t = p->lvals[0]->type->has[0]->type;
    Sym *s = new_Sym();
    s->nesting_depth = f->sym->nesting_depth + 1;
    s->in = f->sym;
    s->type = t;
    Var *v = new_live_Var(s);
    s->var = v;
    PNode *n = new PNode(new Code(Code_SEND));
    n->code->ast = p->code->ast;
    n->lvals.move(p->lvals);
    // A closure of given parts (issues/227), which both backends emit.
    n->prim = prim_make;
    for (Sym *k : {sym_primitive, sym_make, sym_closure}) n->rvals.add(k->var ? k->var : (k->var = new Var(k)));
    n->rvals.add(v);
    n->rvals.add(p->rvals[1]);
    // `super().g` binds the parent's value, which the parent's prototype
    // holds; the instance's own slot holds what overrides it.
    if (Sym *asp = p->rvals[1]->sym ? p->rvals[1]->sym->aspect : nullptr)
      if (asp->self && asp->self != asp && asp->self->var) p->rvals[1] = asp->self->var;
    n->creates = p->creates;
    n->live = n->fa_live = 1;
    p->creates = nullptr;
    p->lvals.clear();
    p->lvals.add(v);
    v->def = p;
    n->lvals[0]->def = n;
    for (PNode *x : p->cfg_succ) {
      x->cfg_pred[x->cfg_pred.index(p)] = n;
      n->cfg_succ.add(x);
    }
    p->cfg_succ.clear();
    p->cfg_succ.add(n);
    n->cfg_pred.add(p);
    inline_check(f);
  }
  if (reads.n) f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
}

static int inline_single_sends(FA *fa) {
  for (Fun *f : fa->funs) split_bound_value_reads(f);

  Map<Fun *, PNode *> single_send;
  Map<Fun *, int> identity_send;
  Map<Fun *, Vec<PNode *> *> chain_send;  // chain of >=2 prim sends (issue 006)
  for (Fun *f : fa->funs) {  // find chain-eligible functions first
    assert(f->live);
    // issues/014: a coroutine (is_generator, and is_async for the
    // same reason) must stay a real function -- inlining it merges
    // its co_yield/co_await-bearing body into a caller that cg.cc
    // never marks as a coroutine, producing invalid/incoherent C++
    // (e.g. co_yield inside a plain-void function). Confirmed by
    // repro: without this guard, a trivial single-call-site generator
    // wrapper got inlined into its caller here.
    if (f->sym->is_generator || f->sym->is_async) continue;
    if (Vec<PNode *> *chain = match_prim_chain(f)) chain_send.put(f, chain);
  }
  for (Fun *f : fa->funs) {  // find single prim send functions
    assert(f->live);
    if (f->sym->is_generator || f->sym->is_async) continue;
    PNode *p = 0, *reply = 0;
    for (PNode *n : f->fa_all_PNodes) {
      if (!n->code || n->code->kind == Code_MOVE || !n->live || !n->fa_live) continue;
      if (is_straight_control(n)) continue;
      // for (Var *v : n->rvals) { assert(v->live || v->constant); }
      if (n->prim == prim_reply) {
        if (!reply) {
          reply = n;
          continue;
        } else {
          p = f->exit;  // bail
          break;
        }
      }
      if (n->code->kind == Code_SEND && is_closure_create(n)) continue;
      if (!p)
        p = n;
      else {
        p = f->exit;  // bail
        break;
      }
    }
    if (!p) {
      // check for identity function
      if (reply) {
        for (int i = 0; i < f->sym->has.n; i++) {
          // if (f->sym->self == f->sym->has.v[i])
          // continue;
          if (reaching_var(reply->rvals[reply->rvals.n - 1], f->sym->has[i]->var)) {
            identity_send.put(f, i + 1);  // offset by 1 to avoid collision with empty (0)
            continue;
          }
        }
      }
      continue;
    }
    // issues/218: a raiser primitive's call is its raiser, which moves with
    // the send (inline_single_pnode copies the callee's `calls` entry).
    if (p == f->exit || p->code->kind != Code_SEND || !p->prim || (f->calls.get(p) && !p->prim->raiser)) continue;
    for (Var *v : p->rvals) {
      Sym *fs = first_var(v)->sym;
      if (is_raiser_rval(p, v)) continue;
      if (!((fs && (f->sym->has.index(fs) >= 0)) || v->sym->is_constant || v->sym->is_symbol)) goto Lskip;
    }
    // ifa/issues/049: a function that can only raise is not "a function
    // returning its one send"; inlining that send would drop the raise.
    // Asked of FA, not of the reply: DCE also kills the reply of a function
    // whose result is merely unused.
    if (!fun_can_return(f)) continue;
    if (reply && !reaching_def(reply->rvals[reply->rvals.n - 1], p)) continue;
    single_send.put(f, p);
  Lskip:;
  }
  // ifa/issues/112: which INPUT to the inlining decision varies? Hash
  // the three, each in a canonical (id-sorted) walk so the probe cannot
  // itself be the thing that moves.
  static int dbg_inl = -1;
  if (dbg_inl < 0) dbg_inl = getenv("IFA_DBG_BODIES") ? 1 : 0;
  if (dbg_inl) {
    Vec<Fun *> fs2;
    for (Fun *f : fa->funs) if (f) fs2.add(f);
    qsort_by_id(fs2);
    unsigned long hc = 1469598103934665603UL, hss = 1469598103934665603UL, hid = 1469598103934665603UL;
#define MIX(h, x) (h = (h ^ (unsigned long)(x)) * 1099511628211UL)
    for (Fun *f : fs2) {
      for (PNode *p : f->fa_all_PNodes) {
        Vec<Fun *> *c = f->calls.get(p);
        MIX(hc, p->id);
        if (c) {
          Vec<Fun *> t;
          for (Fun *x : *c) if (x) t.add(x);
          qsort_by_id(t);
          for (Fun *x : t) MIX(hc, x->id);
        }
        MIX(hc, 0x9e3779b9UL);
      }
      PNode *ss = single_send.get(f);
      MIX(hss, f->id);
      MIX(hss, ss ? ss->id : 0);
      MIX(hid, f->id);
      MIX(hid, identity_send.get(f));
    }
#undef MIX
    // chain_send too -- it gates the OTHER inlining arm.
    unsigned long hch = 1469598103934665603UL;
    for (Fun *f : fs2) {
      Vec<PNode *> *ch = chain_send.get(f);
      hch = (hch ^ (unsigned long)f->id) * 1099511628211UL;
      if (ch) for (PNode *q : *ch) hch = (hch ^ (unsigned long)(q ? q->id : 0)) * 1099511628211UL;
      hch = (hch ^ 0x9e3779b9UL) * 1099511628211UL;
    }
    fprintf(stderr, "INL calls=%lx single=%lx ident=%lx chain=%lx\n", hc, hss, hid, hch);
  }
  for (Fun *f : fa->funs) {
    assert(f->live);
    for (PNode *p : f->fa_all_PNodes) {
      if (!p->live) continue;
      // for (Var *v : p->rvals) { assert(v->live || v->constant); }
      Vec<Fun *> *calls = f->calls.get(p);
      if (p->code && p->code->kind == Code_SEND && !is_closure_call(p)) {
        // inline single send functions
        if (calls && calls->n == 1) {
          Fun *fn = calls->v[0];
          // ifa/issues/165: a receiver that may be None, where the callee's
          // `self` cannot be, needs codegen's None check at THIS call site.
          // Inlining would erase the site (and let the callee's folded
          // `self` stand in for the runtime value).
          if (nil_receiver_rval(p, fn) >= 0) continue;
          Vec<PNode *> *chain = chain_send.get(fn);
          if (chain && !prim_chain_substitution_safe(fn, p, chain)) chain = nullptr;  // ifa/issues/046
          if (chain) {
            inline_prim_chain(f, p, fn, chain);
            record_inline_event(INLINE_PRIM_CHAIN, f, p, fn); dbg_note_inline(INLINE_PRIM_CHAIN, f, p, fn);
          } else {
            PNode *s = single_send.get(fn);
            if (s) {
              inline_single_pnode(f, p, fn, s);
              record_inline_event(INLINE_SINGLE_SEND, f, p, fn); dbg_note_inline(INLINE_SINGLE_SEND, f, p, fn);
            }
            int i = identity_send.get(fn);
            if (i) {
              convert_to_move(f, p, i - 1);
              record_inline_event(INLINE_IDENTITY, f, p, fn); dbg_note_inline(INLINE_IDENTITY, f, p, fn);
            }
          }
        }
      } else {
        PNode *c = simple_closure_call(p);
        if (c) {
          Vec<Var *> rvals;
          rvals.move(p->rvals);
          c->live = 0;
          c->lvals[0]->live = 0;
          if (is_period_prim(c)) {
            p->rvals.add(c->rvals.v[3]);
            p->rvals.add(c->rvals.v[1]);
          } else {
            int parts = c->prim && c->prim->index == P_prim_make ? 3 : 0;  // `make closure`, as split_bound_value_reads writes it
            for (int i = parts; i < c->rvals.n; i++) p->rvals.add(c->rvals[i]);
          }
          for (int i = 1; i < rvals.n; i++) p->rvals.add(rvals[i]);
          record_inline_event(INLINE_CLOSURE, f, p, 0); dbg_note_inline(INLINE_CLOSURE, f, p, 0);
          if (calls && calls->n == 1) {
            Fun *fn = calls->v[0];
            if (nil_receiver_rval(p, fn) >= 0) continue;  // ifa/issues/165, as above
            Vec<PNode *> *chain = chain_send.get(fn);
            if (chain && !prim_chain_substitution_safe(fn, p, chain)) chain = nullptr;  // ifa/issues/046
            if (chain) {
              inline_prim_chain(f, p, fn, chain);
              record_inline_event(INLINE_PRIM_CHAIN, f, p, fn); dbg_note_inline(INLINE_PRIM_CHAIN, f, p, fn);
            } else {
              PNode *s = single_send.get(fn);
              if (s) {
                inline_single_pnode(f, p, fn, s);
                record_inline_event(INLINE_SINGLE_SEND, f, p, fn); dbg_note_inline(INLINE_SINGLE_SEND, f, p, fn);
              }
              int i = identity_send.get(fn);
              if (i) {
                convert_to_move(f, p, i - 1);
                record_inline_event(INLINE_IDENTITY, f, p, fn); dbg_note_inline(INLINE_IDENTITY, f, p, fn);
              }
            }
          }
        }
      }
    }
    inline_check_flush();
    f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
  }
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_all_PNodes) if (p->live) sub_constants(p);
    f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
  }
  return 0;
}

// The values that formal 1 of `f` receives: the selector of a method send, or
// `f` itself.
static bool called_as(Fun *f, Sym *key) {
  for (Fun *w = f; w; w = w->wraps) if (w->sym == key) return true;  // through its default arguments
  MPosition p;
  p.push(1);
  Var *v = f->args.get(cannonicalize_mposition(p));
  if (!v) return false;
  form_AVarMapElem(x, v->avars) {
    if (!x->key || !x->value || ((EntrySet *)x->key)->fun != f) continue;
    for (CreationSet *cs : x->value->out->sorted) if (cs && cs->sym == key) return true;
  }
  return false;
}

// One arm of a call whose callee may be any of several kinds of value: the
// values it takes, and the test that picks it.
class CalleeArm : public gc {
 public:
  Sym *key = nullptr;    // a selector, or a function; null: what no test claims
  bool closure = false;  // `key` is the closure's first part, not the value
  Vec<Sym *> types;
  Vec<Sym *> objects;  // what a closure of the selector `key` holds
  Vec<Fun *> funs;
};

// The arms of `v`'s call, or false when one kind of value is all it holds or
// one of them has no test. Order: a function is compared by its address,
// before a closure's first part is read.
static bool callee_arms(Var *v, Vec<Fun *> &calls, Vec<CalleeArm *> &arms) {
  if (!v || !v->type) return false;
  Vec<CreationSet *> values;
  form_AVarMapElem(x, v->avars) if (x->value) for (CreationSet *cs : x->value->out->sorted)
    if (cs && !values.in(cs)) values.add(cs);
  qsort_by_id(values);
  auto concrete = [](CreationSet *cs) { return to_concrete_type(cs->type ? cs->type : cs->sym); };
  Vec<CalleeArm *> plains, closures;
  CalleeArm *rest = new CalleeArm;
  auto arm_for = [](Vec<CalleeArm *> &in, Sym *key, bool closure) {
    for (CalleeArm *a : in) if (a->key == key) return a;
    CalleeArm *a = new CalleeArm;
    a->key = key;
    a->closure = closure;
    in.add(a);
    return a;
  };
  bool nil = false;
  for (CreationSet *cs : values) {
    Sym *m = concrete(cs);
    if (!m) return false;
    if (m == sym_nil_type) {
      nil = true;
    } else if (cs->sym->is_fun) {
      arm_for(plains, cs->sym, false)->types.set_add(m);
    } else if (cs->sym == sym_closure) {
      AVar *a = cs->vars.n ? cs->vars[0] : nullptr;
      if (!a || a->out->sorted.n != 1) return false;
      Sym *key = a->out->sorted[0]->sym;
      if (!key || (!key->is_symbol && !key->is_fun)) return false;
      CalleeArm *arm = arm_for(closures, key, true);
      arm->types.set_add(m);
      if (!key->is_symbol) continue;
      if (cs->vars.n != 2) return false;
      AVar *recv = cs->vars[1];
      // A read that found the class's own value for some receivers keeps the
      // ones the selector dispatches apart (period_bindings).
      PNode *def = cs->defs.n == 1 ? cs->defs[0]->var->def : nullptr;
      if (def && def->prim && def->prim->index == P_prim_period && def->tvals.n > 7 && def->tvals[7])
        if (AVar *r = def->tvals[7]->avars.get(cs->defs[0]->contour)) if (r->restrict) recv = r;
      for (CreationSet *o : recv->out->sorted) arm->objects.set_add(concrete(o));
    } else if (cg_has_classtag(m)) {
      rest->types.set_add(m);  // an instance: its first word is a class's address
    } else
      return false;
  }
  // One function, one function's closures, or instances only: both backends
  // call through them as they are.
  if (plains.n + closures.n + (rest->types.n ? 1 : 0) < 2 && (!closures.n || !closures[0]->key->is_symbol)) return false;
  for (Fun *f : calls) {
    bool claimed = false;
    for (CalleeArm *a : plains) if (called_as(f, a->key)) { a->funs.add(f); claimed = true; }
    for (CalleeArm *a : closures) if (called_as(f, a->key)) { a->funs.add(f); claimed = true; }
    if (!claimed) rest->funs.add(f);
  }
  arms.append(plains);
  arms.append(closures);
  if (rest->types.n || rest->funs.n) arms.add(rest);
  for (CalleeArm *a : arms) if (!a->funs.n || !a->types.n) return false;
  // None is found where a closure's first part is read, or by the last arm.
  if (nil) {
    if (closures.n)
      for (CalleeArm *a : closures) a->types.set_add(sym_nil_type);
    else
      arms[arms.n - 1]->types.set_add(sym_nil_type);
  }
  return true;
}

static Var *new_typed_var(Fun *f, Sym *type) {
  Sym *s = new_Sym();
  s->nesting_depth = f->sym->nesting_depth + 1;
  s->in = f->sym;
  s->type = type;
  Var *v = new_live_Var(s);
  s->var = v;
  v->type = type;
  return v;
}

// The function `fn` as a value; a function is its own type.
static Var *fun_var(Sym *fn) {
  Var *v = new Var(fn);
  v->type = fn;
  return v;
}

static Var *sym_var(Sym *s) { return s->var ? s->var : (s->var = new Var(s)); }

static PNode *new_live_pnode(Code_kind kind, PNode *at) {
  PNode *n = new PNode(new Code(kind));
  n->code->ast = at->code->ast;
  n->live = n->fa_live = 1;
  return n;
}

static PNode *new_label_pnode(PNode *at) {
  PNode *n = new_live_pnode(Code_LABEL, at);
  n->code->label[0] = if1_alloc_label(if1);
  n->code->label[0]->code = n->code;
  return n;
}

static void cfg_edge(PNode *a, PNode *b) {
  a->cfg_succ.add(b);
  b->cfg_pred.add(a);
}

// `n` = part `i` of the closure `v`.
static PNode *closure_part_pnode(PNode *at, Var *v, int i, Var *dst) {
  Immediate imm;
  imm.v_int64 = i;
  imm.const_kind = IF1_NUM_KIND_INT;
  imm.num_index = IF1_INT_TYPE_64;
  Sym *k = if1_const(if1, sym_int64, i ? "1" : "0", &imm);
  PNode *n = new_live_pnode(Code_SEND, at);
  n->prim = prim_index_object;
  n->rvals.add(sym_var(if1_make_symbol(if1, "index_object")));
  n->rvals.add(v);
  n->rvals.add(sym_var(k));
  n->rvals[2]->type = k->type;
  n->lvals.add(dst);
  dst->def = n;
  return n;
}

// pyc issues/255 and 260: a call of a bound method that stays a value (`m = o.g`
// called twice, or passed on), whose object's class decides the method; or of
// a value that may be methods of several names, or a method and a function.
// The value says which: a function is its address, and
// a closure's first part is its method's selector (or its function). So
//
//   r = v(args)   becomes   if v is f: r = f(args)
//                           elif v[0] is g: r = v[1].g(args)
//                           else: r = (v as what is left)(args)
//
// and each arm's call is one both backends already dispatch.
static void split_callees(Fun *f) {
  Vec<PNode *> sends;
  for (PNode *p : f->fa_all_PNodes) {
    if (!p->live || !p->fa_live || !p->code || p->code->kind != Code_SEND || p->prim || !p->rvals.n || p->phi.n ||
        p->phy.n || p->cfg_succ.n != 1 || p->lvals.n > 1 || p == f->exit)
      continue;
    Vec<Fun *> *calls = f->calls.get(p);
    Vec<CalleeArm *> arms;
    if (calls && calls->n > 1 && callee_arms(p->rvals[0], *calls, arms)) sends.add(p);
  }
  for (PNode *p : sends) {
    inline_check(f);
    Vec<CalleeArm *> arms;
    Var *v = p->rvals[0];
    callee_arms(v, *f->calls.get(p), arms);
    Var *res = p->lvals.n ? p->lvals[0] : nullptr;
    PNode *join = new_label_pnode(p), *phi = nullptr;
    if (res && res->live) {
      phi = new_live_pnode(Code_MOVE, p);
      phi->lvals.add(res);
      res->def = phi;
      join->phi.add(phi);
    }
    PNode *first = nullptr, *last = nullptr;
    auto append = [&](PNode *n) {
      if (last) cfg_edge(last, n);
      else first = n;
      last = n;
    };
    auto narrow = [&](Vec<Sym *> &types) {
      Var *w = new_typed_var(f, concrete_type_set_to_type(types));
      PNode *m = new_live_pnode(Code_MOVE, p);
      m->rvals.add(v);
      m->lvals.add(w);
      w->def = m;
      append(m);
      return w;
    };
    Var *part = nullptr;
    for (int i = 0; i < arms.n; i++) {
      CalleeArm *a = arms[i];
      PNode *iff = nullptr;
      if (i < arms.n - 1) {
        if (a->closure && !part) {
          Vec<Sym *> all;
          for (CalleeArm *c : arms) if (c->closure) all.set_union(c->types);
          Var *w = narrow(all);
          part = new_typed_var(f, sym_symbol);
          append(closure_part_pnode(p, w, 0, part));
        }
        Var *cond = new_typed_var(f, sym_bool);
        PNode *is = new_live_pnode(Code_SEND, p);
        is->prim = prim_is;
        is->rvals.add(sym_var(sym_primitive));
        is->rvals.add(sym_var(if1_make_symbol(if1, "is")));
        is->rvals.add(a->closure ? part : v);
        is->rvals.add(a->key->is_fun ? new Var(a->key) : sym_var(a->key));
        is->lvals.add(cond);
        cond->def = is;
        append(is);
        iff = new_live_pnode(Code_IF, p);
        iff->rvals.add(cond);
        append(iff);
        PNode *yes = new_label_pnode(p);
        iff->code->label[0] = yes->code->label[0];
        append(yes);
      }
      Var *callee = narrow(a->types);
      // The same Code: the call edges are matched to a call by it.
      PNode *call = new_live_pnode(Code_SEND, p);
      call->code = p->code;
      if (a->closure && a->key->is_symbol) {
        // The method send `[g, object, args]` (issues/255).
        Var *o = new_typed_var(f, concrete_type_set_to_type(a->objects));
        append(closure_part_pnode(p, callee, 1, o));
        call->rvals.add(sym_var(a->key));
        call->rvals.add(o);
      } else
        call->rvals.add(callee);
      for (int k = 1; k < p->rvals.n; k++) call->rvals.add(p->rvals[k]);
      if (res) {
        Var *r = phi ? new_typed_var(f, res->type) : res;
        call->lvals.add(r);
        if (phi) {
          r->def = call;
          phi->rvals.add(r);
        }
      }
      Vec<Fun *> *fs = new Vec<Fun *>;
      fs->copy(a->funs);
      f->calls.put(call, fs);
      append(call);
      PNode *go = new_live_pnode(Code_GOTO, p);
      go->code->label[0] = join->code->label[0];
      append(go);
      cfg_edge(go, join);
      if (iff) {
        PNode *no = new_label_pnode(p);
        iff->code->label[1] = no->code->label[0];
        cfg_edge(iff, no);
        last = no;
      }
    }
    for (PNode *x : p->cfg_pred) {
      x->cfg_succ[x->cfg_succ.index(p)] = first;
      first->cfg_pred.add(x);
    }
    PNode *next = p->cfg_succ[0];
    next->cfg_pred[next->cfg_pred.index(p)] = join;
    join->cfg_succ.add(next);
    f->calls.put(p, nullptr);
    if (f->entry == p) f->entry = first;
    f->collect_PNodes(f->fa_all_PNodes);
    inline_check(f);
  }
  if (sends.n) f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
}

// pyc issues/261: `t = o.g` where g is a static method in some of the classes
// `o` may have, so the read is a plain function for those and a bound method
// for others:
//
//   if o is a C: t = C.g
//   elif o is a D: t = D.g
//   else: t = o.g
//
// Subclasses are tested first, since an instance of one is one of its base; so
// a subclass whose own g is not static has a test too.
static void split_static_reads(Fun *f) {
  class Arm : public gc {
   public:
    Sym *cls;
    Sym *fn;  // null: a bound method, read as `o.g`
    Vec<Sym *> types;
  };
  Vec<PNode *> reads;
  for (PNode *p : f->fa_all_PNodes)
    if (p->live && p->fa_live && p->prim && p->prim->index == P_prim_period && p->lvals.n == 1 && p->lvals[0]->live &&
        p->rvals.n >= 4 && !p->phi.n && !p->phy.n && p->cfg_succ.n == 1 && p != f->exit)
      reads.add(p);
  bool changed = false;
  for (PNode *p : reads) {
    Var *o = p->rvals[1], *res = p->lvals[0];
    Vec<Arm *> arms;
    Vec<Sym *> rest, others, fns;  // `others`: each of `rest`'s class
    bool ok = true, meta = false;
    int n_types = 0;
    form_AVarMapElem(x, o->avars) {
      if (!x->key || !x->value || ((EntrySet *)x->key)->fun != f) continue;
      for (CreationSet *cs : x->value->out->sorted) {
        Sym *m = to_concrete_type(cs->type ? cs->type : cs->sym);
        Sym *fn = m ? static_method_read(p, (EntrySet *)x->key, cs) : nullptr;
        if (cs->sym->is_meta_type) meta = true;
        if (!m) {
          ok = false;
          continue;
        }
        if (!fn) {
          if (!rest.in(m)) rest.add(m), others.add(cs->sym);
          continue;
        }
        if (!fns.in(fn)) fns.add(fn);
        Arm *a = nullptr;
        for (Arm *y : arms) if (y->cls == cs->sym) a = y;
        if (!a) {
          a = new Arm;
          a->cls = cs->sym;
          a->fn = fn;
          arms.add(a);
        }
        if (a->fn != fn || !cg_has_classtag(m)) ok = ok && cs->sym->is_meta_type;
        if (!a->types.in(m)) a->types.add(m), n_types++;
      }
    }
    bool same = fns.n == 1 && !rest.n;
    if (!ok || !arms.n || (!same && meta)) continue;
    if (n_types + rest.n < 2 && !(o->sym && o->sym->aspect)) continue;  // the backends read one class's member
    inline_check(f);
    changed = true;
    if (same) {
      p->prim = nullptr;
      p->code = new_live_pnode(Code_MOVE, p)->code;
      p->rvals.clear();
      p->rvals.add(fun_var(fns[0]));
      p->creates = nullptr;
      continue;
    }
    int n_static = arms.n;
    for (int i = 0; i < rest.n; i++) {
      bool sub = false;
      for (int k = 0; k < n_static; k++) if (arms[k]->cls->specializers.set_in(others[i])) sub = true;
      if (!sub) continue;
      Arm *a = nullptr;
      for (Arm *y : arms) if (y->cls == others[i]) a = y;
      if (!a) {
        a = new Arm;
        a->cls = others[i];
        a->fn = nullptr;
        arms.add(a);
      }
      a->types.add(rest[i]);
      rest[i] = nullptr;
    }
    {
      Vec<Sym *> left;
      for (Sym *m : rest) if (m) left.add(m);
      rest.move(left);
    }
    Vec<Arm *> order;
    while (order.n < arms.n)
      for (Arm *a : arms) {
        if (order.in(a)) continue;
        bool wait = false;
        for (Arm *b : arms)
          if (b != a && !order.in(b) && a->cls->specializers.set_in(b->cls)) wait = true;
        if (!wait) order.add(a);
      }
    PNode *join = new_label_pnode(p), *phi = new_live_pnode(Code_MOVE, p);
    phi->lvals.add(res);
    res->def = phi;
    join->phi.add(phi);
    PNode *first = nullptr, *last = nullptr;
    auto append = [&](PNode *n) {
      if (last) cfg_edge(last, n);
      else first = n;
      last = n;
    };
    auto finish = [&](PNode *n, Var *r) {
      n->lvals.add(r);
      r->def = n;
      phi->rvals.add(r);
      append(n);
      PNode *go = new_live_pnode(Code_GOTO, p);
      go->code->label[0] = join->code->label[0];
      append(go);
      cfg_edge(go, join);
    };
    Vec<Sym *> bound;
    form_AVarMapElem(x, res->avars) if (x->key && x->value && ((EntrySet *)x->key)->fun == f)
      for (CreationSet *cs : x->value->out->sorted)
        if (!cs->sym->is_static_method) bound.set_add(to_concrete_type(cs->type ? cs->type : cs->sym));
    auto read_of = [&](Vec<Sym *> &types) {
      Var *w = new_typed_var(f, concrete_type_set_to_type(types));
      w->sym->aspect = o->sym->aspect;
      PNode *m = new_live_pnode(Code_MOVE, p);
      m->rvals.add(o);
      m->lvals.add(w);
      w->def = m;
      append(m);
      PNode *read = new_live_pnode(Code_SEND, p);
      read->code = p->code;
      read->prim = p->prim;
      read->creates = p->creates;
      read->rvals.copy(p->rvals);
      read->rvals[1] = w;
      finish(read, new_typed_var(f, concrete_type_set_to_type(bound)));
    };
    for (int i = 0; i < order.n; i++) {
      Arm *a = order[i];
      PNode *iff = nullptr;
      if (i < order.n - 1 || rest.n) {
        Var *cond = new_typed_var(f, sym_bool);
        PNode *is = new_live_pnode(Code_SEND, p);
        is->prim = prim_isinstance;
        is->rvals.add(sym_var(sym_primitive));
        is->rvals.add(sym_var(if1_make_symbol(if1, "isinstance")));
        is->rvals.add(o);
        is->rvals.add(sym_var(a->cls));
        is->lvals.add(cond);
        cond->def = is;
        append(is);
        iff = new_live_pnode(Code_IF, p);
        iff->rvals.add(cond);
        append(iff);
        PNode *yes = new_label_pnode(p);
        iff->code->label[0] = yes->code->label[0];
        append(yes);
      }
      if (a->fn) {
        PNode *m = new_live_pnode(Code_MOVE, p);
        m->rvals.add(fun_var(a->fn));
        finish(m, new_typed_var(f, res->type));
      } else
        read_of(a->types);
      if (iff) {
        PNode *no = new_label_pnode(p);
        iff->code->label[1] = no->code->label[0];
        cfg_edge(iff, no);
        last = no;
      }
    }
    if (rest.n) read_of(rest);
    for (PNode *x : p->cfg_pred) {
      x->cfg_succ[x->cfg_succ.index(p)] = first;
      first->cfg_pred.add(x);
    }
    PNode *next = p->cfg_succ[0];
    next->cfg_pred[next->cfg_pred.index(p)] = join;
    join->cfg_succ.add(next);
    if (f->entry == p) f->entry = first;
    f->collect_PNodes(f->fa_all_PNodes);
    inline_check(f);
  }
  if (changed) f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
}

int simple_inlining(FA *fa) {
  // Issue 022: iterate `inline_single_sends` until a pass
  // produces no new INLINE events.  The first pass collapses
  // first-order single-SEND wrappers; the chain-matcher
  // infrastructure from issue 006 then has a shot at any
  // straight-line chains those collapses exposed, on the
  // second pass.  `inline_single_sends` calls
  // `f->collect_Vars(&f->fa_all_PNodes)` per fun (above), so
  // the per-fun PNode index is rebuilt between passes — no
  // staleness.
  //
  // The cap is defensive: real codebases shouldn't produce
  // deep wrapper chains, and the chain matcher absorbs
  // straight-line chains in one pass anyway.  Iteration count
  // is counted by inline_n_applied, never by the event sidecar.
  const int max_passes = 4;
  for (int pass = 0; pass < max_passes; pass++) {
    int before = inline_n_applied;
    inline_single_sends(fa);
    if (inline_n_applied == before) break;
  }
  for (Fun *f : fa->funs) split_callees(f);
  for (Fun *f : fa->funs) split_static_reads(f);  // after all of those, which look at the reads
  // ifa/issues/112: the DECISIONS themselves, in the order taken.
  static int dbg_ev = -1;
  if (dbg_ev < 0) dbg_ev = getenv("IFA_DBG_BODIES") ? 1 : 0;
  if (dbg_ev) {
    unsigned long he = 1469598103934665603UL;
    for (InlineEvent *e : inline_events_storage) {
      he = (he ^ (unsigned long)e->kind) * 1099511628211UL;
      he = (he ^ (unsigned long)(e->caller ? e->caller->id : 0)) * 1099511628211UL;
      he = (he ^ (unsigned long)(e->pnode ? e->pnode->id : 0)) * 1099511628211UL;
      he = (he ^ (unsigned long)(e->callee ? e->callee->id : 0)) * 1099511628211UL;
    }
    fprintf(stderr, "INLEVENTS n=%d h=%lx | decisions n=%d h=%lx\n", inline_events_storage.n, he, dbg_inl_n, dbg_inl_hash);
  }
  return 0;
}
