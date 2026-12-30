#include "ifadefs.h"

#include <algorithm>
#include <map>
#include <chrono>
#include <unordered_map>
#include <unordered_set>
#include <set>
#include <vector>
#include <gc/gc_mark.h>
#include "fa.h"
#include "fa_flags.h"
#include "fa_census.h"
#include "ast.h"
#include "builtin.h"
#include "clone.h"
#include "repr.h"
#include "dead.h"
#include "fail.h"
#include "fun.h"
#include "graph.h"
#include "html.h"
#include "if1.h"
#include "inline.h"
#include "log.h"
#include "pattern.h"
#include "pdb.h"
#include "pnode.h"
#include "prim.h"
#include "timer.h"
#include "var.h"
#include "fa_internal.h"

// ifa/167: shared with fa_debug.cc -- declared in fa_internal.h.
Vec<EntrySet *> ed_applied;  // one split per contour per pass
const char *kStageName[FA::kNumFAPassStages] = {
    "TYPE_CONFL",  "MARK_TYPE",   "SETTER",      "SETTER_OF_SETTER", "MARK_SETTER",
    "MARK_SET_OF_SET", "VIOLATION", "PER_CS_RECV", "CSM_ELEM_CS",  "CPA",
    "CS_DEF_PART", "CONST_DEMAND"};


#include <functional>
#include <set>
#include <string>

// ifa/issues/074: which splitter stage is running, for the per-stage
// churn probes (IFA_DBG_STAGE). -1 outside extend_analysis.
static int cur_split_stage = -1;
static cchar *cur_split_subkind = nullptr;
static CreationSet *cur_split_demand_cs = nullptr;
static ATypeViolation *cur_split_viol = nullptr;
static cchar *cur_split_note = nullptr;
bool fgraph_pass_contours = false;
int write_code_exit = 0;
int analysis_pass = 0;
// IFA_DBG_LOGFROM=N: hold the -l log tags off until analysis pass N, so the
// splitting log of a long analysis covers only the passes being looked at.
// A diagnostic, not a lever: it changes what is written, never what is done.
static void dbg_log_from_pass() {
  static int from = -2;
  static char saved[256];
  if (from == -2) {
    cchar *e = getenv("IFA_DBG_LOGFROM");
    from = e ? atoi(e) : -1;
    if (from > 0) {
      memcpy(saved, log_tag, sizeof(saved));
      memset(log_tag, 0, sizeof(log_tag));
    }
  }
  if (from > 0 && analysis_pass >= from) {
    memcpy(log_tag, saved, sizeof(saved));
    from = -1;
  }
}
// Set when extend_analysis stops splitting (a stall guard or the pass cap)
// after this pass's split stages already ran: their splits rebound edges to
// new, not yet analyzed contours, so one more pass -- with splitting
// suppressed (`pass_limit_hit`) -- must run before the result is used, even
// past the pass cap. Stopping instead left edges bound to argless EntrySets
// that clone() then attached to an arbitrary clone of the callee: a call
// dispatched to the wrong function in the generated code (a list-length
// fold called the list-reversing fold's clone and returned a pointer).
static bool settle_pass_pending = false;
// Set when a split stage moved a call by a "stable" ledger route: one it does
// not call progress (ifa/issues/055), so it may be all the last pass did. The
// contour it moved the call to has not seen it either: settle.
static bool stable_route_moved = false;
FA *fa = nullptr;
static Timer pass_timer, match_timer, extend_timer;
static long fa_rounds_total();  // ifa/207
// ifa/111 probe: the units the propagation worklists actually process.
// `examined_avar_count` counts the SPLITTER's exhaustive sweep, not this,
// so per-unit cost cannot be derived from it. PYC_DBG_WORK=1 to print.
// ifa/issues/111: selective (closure-scoped) per-pass invalidation
// instead of clear_results()'s full from-bottom reset. Default OFF --
// M2 landed this switch and the differential harness BEFORE any
// behaviour change, deliberately: the failure mode that matters here
// is silent precision drift, not a crash, so the equivalence check has
// to exist before there is anything to check.
//
// File-local rather than an EXTERN in common/fail.h beside ifa_narrow:
// adding a global there makes ifa-test pull main.o out of libifa_gc.a
// to resolve it, which then collides on log_tag and wants
// compile_one_file. Nothing outside fa.cc needs to see this.
static int ifa_selective = 0;

// ifa/issues/111 M1: EntrySets whose incoming-edge set changed this
// pass. `es->split` alone is NOT the full seed: split_edges signals
// `again` on a REDISPATCH (`ee->to != old`), which retargets an
// existing edge to an ALREADY-EXISTING EntrySet -- no new contour, no
// split mark. Both the old and new target lose/gain an input, so both
// (and their forward closures) are invalidated. Cleared by
// clear_splits() alongside the split marks.
static Vec<EntrySet *> fa_pass_retargeted;

static int application(PNode *p, EntrySet *es, AVar *fun, CreationSet *s, Vec<AVar *> &args, Vec<cchar *> &names,
                       int is_closure, Partial_kind partial, PNode *visibility_point, Vec<CreationSet *> *closures);

// ESBLOCK's outcome ledger; see esblock_note_merge.
static std::map<EntrySet *, std::set<std::pair<CreationSet *, EntrySet *>>> esblock_product;
static std::set<std::pair<CreationSet *, EntrySet *>> esblock_futile;

// Reset all module-level analysis state. Called by ifa_reset() so test
// runners can use a fresh IF1 without stale ATypes, worklists, or IDs
// from a prior run leaking in.
// Store-separation demand, named by a front end (ifa.h). See
// split_css_by_stores.
static Vec<Sym *> store_demanded_syms;
void ifa_demand_store_separation(Sym *s) {
  if (s) store_demanded_syms.set_add(s);
}

// Root-separation demand, named by a front end (ifa.h): objects of a
// type that two named roots (a language's tasks) can reach must not share a
// CreationSet. See split_css_by_roots.
static Vec<Sym *> root_demanded_syms, demand_roots;
void ifa_demand_root_separation(Sym *type, Sym *root) {
  if (type) root_demanded_syms.set_add(type);
  if (root) demand_roots.set_add(root);
}

// Site-separation demand, named by a front end (ifa.h): each creation point
// (allocation site) of a demanded type has a CreationSet of its own. See
// split_css_by_sites.
static Vec<Sym *> site_demanded_syms;
void ifa_demand_site_separation(Sym *type) {
  if (type) site_demanded_syms.set_add(type);
}

static Vec<Sym *> content_demanded_syms;
void ifa_demand_content_separation(Sym *held) {
  if (held) content_demanded_syms.set_add(held);
}

void fa_reset() {
  analysis_pass = 0;
  dbg_log_from_pass();
  content_demanded_syms.clear();
  site_demanded_syms.clear();
  store_demanded_syms.clear();
  root_demanded_syms.clear();
  demand_roots.clear();
  esblock_product.clear();
  esblock_futile.clear();
  settle_pass_pending = false;
  // Canonical types now live on TypeWorld per FA; FA destruction
  // handles them.
  // id counters live on FA now; FA destruction handles them.
  fa = nullptr;
  pass_timer.reset();    match_timer.reset();    extend_timer.reset();
  memset(pass_timer.accumulator,   0, sizeof(pass_timer.accumulator));
  memset(match_timer.accumulator,  0, sizeof(match_timer.accumulator));
  memset(extend_timer.accumulator, 0, sizeof(extend_timer.accumulator));
  // hash-cons caches (cannonical_atypes / cannonical_setters /
  // type_fold_cache / type_violation_hash) and the worklists are
  // now per-FA on FA::type_world / FA itself. FA destruction
  // handles them.
}

// ---------------------------------------------------------------------------
// FA-pass-event sidecar (issue 003). Disabled by default; production
// pays nothing. Mirrors InlineEvent in ifa/optimize/inline.cc.
// ---------------------------------------------------------------------------
// fa_events_enabled and fa_events_storage are now members of FA.
// The free functions below delegate via `pdb->fa` because they are
// called *before* FA::analyze sets the global `fa` pointer.

// The request is sticky: drivers enable events while parsing options, when
// pdb->fa does not exist yet (that call used to do nothing), so the FA
// constructor reads fa_events_requested.
bool fa_events_requested = false;
void fa_events_enable()  { fa_events_requested = true;  if (pdb && pdb->fa) pdb->fa->fa_events_enabled = true; }
void fa_events_disable() { fa_events_requested = false; if (pdb && pdb->fa) pdb->fa->fa_events_enabled = false; }
void fa_events_reset()   { if (pdb && pdb->fa) pdb->fa->fa_events_storage.clear(); }
const Vec<FAPassEvent *> &fa_events_get() {
  static const Vec<FAPassEvent *> empty;
  return (pdb && pdb->fa) ? pdb->fa->fa_events_storage : empty;
}

// Issue 033 M0: display name for a FAPassStage, for -v measurement
// output. Order matches the enum in fa.h.
static const char *fa_pass_stage_name(FAPassStage stage) {
  static const char *names[FA::kNumFAPassStages] = {
      "type_confluence", "mark_type",   "setter",         "setter_of_setter", "mark_setter",
      "mark_setter_of_setter", "violation", "per_cs_receiver", "csm_element_cs",
      "cartesian_product",     "cs_def_partition", "const_demand",
  };
  int i = (int)stage;
  return (i >= 0 && i < FA::kNumFAPassStages) ? names[i] : "?";
}

static void record_fa_event(FAPassStage stage, int splits, int ess_before, int css_before, int viol_before) {
  if (!fa->fa_events_enabled) return;
  FAPassEvent *e = new FAPassEvent;
  e->pass = analysis_pass + 1;  // extend_analysis hasn't incremented yet
  e->stage = stage;
  e->splits = splits;
  e->ess_before = ess_before;
  e->ess_after = fa->ess.n;
  e->css_before = css_before;
  e->css_after = fa->css.n;
  e->violations_before = viol_before;
  // type_violations is a Vec used as a pointer-set; `.n` is the
  // open-addressed table capacity (varies non-deterministically as
  // probe chains may or may not trigger set_expand), not the live
  // element count. Use `.set_count()` to report the actual number
  // of distinct violations. See issue 009.
  e->violations_after = fa->type_violations.set_count();
  if (getenv("IFA_DEBUG_VIOLATIONS")) {
    fprintf(stderr, "VIOL_EVENT pass=%d stage=%d viol.n=%d viol.set_count=%d\n",
            e->pass, (int)stage, fa->type_violations.n, fa->type_violations.set_count());
  }
  fa->fa_events_storage.add(e);
}


AVar *unique_AVar(Var *v, void *contour) {
  assert(contour);
  AVar *av = v->avars.get(contour);
  if (av) return av;
  av = new AVar(v, contour);
  v->avars.put(contour, av);
  return av;
}

AVar *unique_AVar(Var *v, EntrySet *es) {
  assert(es);
  AVar *av = v->avars.get(es);
  if (av) return av;
  av = new AVar(v, es);
  v->avars.put(es, av);
  av->contour_is_entry_set = 1;
  if (v->sym->is_lvalue) {
    av->lvalue = new AVar(v, es);
    av->lvalue->is_lvalue = 1;
    av->lvalue->contour_is_entry_set = 1;
  }
  return av;
}

CreationSet::CreationSet(Sym *s)
    : sym(s),
      dfs_color(DFS_white),
      clone_for_constants(0),
      added_element_var(0),
      closure_used(0),
      tuple_able(0),
      no_static_arity(0),
      static_arity(-1),
      atype(nullptr),
      equiv(nullptr),
      type(nullptr) {
  id = fa->creation_set_id++;
  fa->all_creation_sets.add(this);  // ifa/issues/098: authoritative list for clear_results
}

CreationSet::CreationSet(CreationSet *cs)
    : dfs_color(DFS_white), added_element_var(0), closure_used(0), tuple_able(0),
      no_static_arity(0), static_arity(-1), atype(nullptr), equiv(nullptr), type(nullptr) {
  sym = cs->sym;
  no_static_arity = cs->no_static_arity;  // issues/110: durable, so splits inherit it
  static_arity = cs->static_arity;        // ifa/132: ditto -- a split child has its parent's arity
  // ifa/issues/066: durable lineage, collapsed to the root as we go.
  split_origin = cs->split_origin ? cs->split_origin : cs;
  id = fa->creation_set_id++;
  fa->all_creation_sets.add(this);  // ifa/issues/098: authoritative list for clear_results
  clone_for_constants = cs->clone_for_constants;
  for (AVar *v : cs->vars) {
    AVar *iv = unique_AVar(v->var, this);
    add_var_constraint(iv);
    vars.add(iv);
    if (iv->var->sym->name) var_map.put(iv->var->sym->name, iv);
  }
  sym->creators.add(this);
}

EntrySet::EntrySet(Fun *af)
    : fun(af), dfs_color(DFS_white), in_es_worklist(0), can_raise(0), split(nullptr), equiv(nullptr) {
  id = fa->entry_set_id++;
  fa->all_entry_sets.add(this);  // ifa/issues/098: authoritative list for clear_results
}

AVar *make_AVar(Var *v, EntrySet *es) {
  if (v->sym->nesting_depth) {
    if (v->sym->nesting_depth != es->fun->sym->nesting_depth + 1)
      return unique_AVar(v, es->display[v->sym->nesting_depth - 1]);
    return unique_AVar(v, es);
  }
  if (v->is_internal) return unique_AVar(v, es);
  return unique_AVar(v, GLOBAL_CONTOUR);
}

// static inline AVar *make_AVar(Var *v, AEdge *e) { return make_AVar(v, e->to); }

AType *make_AType(CreationSet *cs) {
  if (cs->atype) return cs->atype;
  return cs->atype = type_cannonicalize(new AType(cs));
}

AType *make_abstract_type(Sym *s) {
  s = unalias_type(s);
  AType *a = s->abstract_type;
  if (a) return a;
  CreationSet *cs = new CreationSet(s);
  if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
  return s->abstract_type = make_AType(cs);
}

// issues/220: a class VALUE (`k = D`, `type(o)`) is one object. The meta
// sym's abstract CreationSet cannot stand for it: having no defs, it reads
// as "this class or any subclass" (cs_is_concrete), so a union of the values
// B and D(B) is absorbed into B, and a filter needs exactly that reading
// (an inherited classmethod's `cls` admits D). The value is a second
// CreationSet of the meta sym, concrete by cs_is_concrete's own rule, one
// per class, with the same lifetime as `Sym::abstract_type`.
static Map<Sym *, AType *> class_value_types;
AType *make_class_value_type(Sym *s) {
  s = unalias_type(s);
  if (!s || !s->is_meta_type) return make_abstract_type(s);
  if (AType *a = class_value_types.get(s)) return a;
  make_abstract_type(s);  // the abstract CS is v[0]: the value is not it
  CreationSet *cs = new CreationSet(s);
  if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
  AType *a = make_AType(cs);
  class_value_types.put(s, a);
  return a;
}

// Look the type up before allocating it: most calls name a type that is
// already canonical, and the AType built to find that out was garbage. See
// type_cannonical_find, which never allocates on the collected heap.
AType *make_AType(Vec<CreationSet *> &css) {
  if (AType *hit = type_cannonical_find(css)) return hit;
  AType *t = new AType();
  t->set_union(css);
  return type_cannonicalize(t);
}

AType *AType::constants() {
  AType *t = new AType();
  for (CreationSet *cs : this->sorted) if (cs->sym->constant) t->set_add(cs);
  return type_cannonicalize(t);
}

static inline bool restrict_pred_keeps(AVar *v, CreationSet *cs) {
  switch (v->restrict_pred) {
    case RP_IsNilType:    return cs && cs->sym && cs->sym->type == sym_nil_type;
    case RP_IsNotNilType: return cs && cs->sym && cs->sym->type != sym_nil_type;
    case RP_IsInstanceOf:
      return cs && cs->sym && v->restrict_pred_cls && v->restrict_pred_cls->meta_type &&
             v->restrict_pred_cls->meta_type->implementors.in(cs->sym->type);
    case RP_NotInstanceOf:
      return cs && cs->sym && v->restrict_pred_cls && v->restrict_pred_cls->meta_type &&
             !v->restrict_pred_cls->meta_type->implementors.in(cs->sym->type);
    case RP_MayHaveMember:
      return cs && v->restrict_pred_cls && cs_has_member(cs, v->restrict_pred_cls->name) != CS_MEMBER_NO;
    case RP_MayLackMember:
      return cs && v->restrict_pred_cls && cs_has_member(cs, v->restrict_pred_cls->name) != CS_MEMBER_YES;
    case RP_FrontendTest:
      return cs && if1->callback->narrowing_test_holds(v->restrict_pred_cls, cs);
    case RP_NotFrontendTest:
      return cs && !if1->callback->narrowing_test_holds(v->restrict_pred_cls, cs);
    case RP_IsInstanceOfAny:
    case RP_NotInstanceOfAny: {
      if (!cs || !cs->sym || !v->restrict_pred_classes) return true;
      bool any = false;
      for (CreationSet *c2 : v->restrict_pred_classes->sorted)
        if (c2 && c2->sym && c2->sym->meta_type && c2->sym->meta_type->implementors.in(cs->sym->type)) {
          any = true;
          break;
        }
      return v->restrict_pred == RP_IsInstanceOfAny ? any : !any;
    }
    default:
      return true;
  }
}

static AType *apply_restrict_pred(AVar *v, AType *t) {
  if (v->restrict_pred == RP_None) return t;
  if (t == fa->type_world.bottom_type || t == fa->type_world.top_type) return t;
  AType *r = new AType();
  for (CreationSet *cs : t->sorted)
    if (restrict_pred_keeps(v, cs)) r->set_add(cs);
  return type_cannonicalize(r);
}

// A send that does not complete gates the walk past it (gate_send). The
// gate is on the send's result AVar, in the send's own contour, and it is
// lifted by re-walking that contour, which re-asks the question.
static void resume_walk(EntrySet *es, PNode *p);
static Vec<PNode *> *ifs_testing(Fun *f, Var *v);
// pyc issues/226: the IFs each disjunction operand gates (gates_narrowed_if).
static Map<AVar *, Vec<PNode *> *> narrowed_if_gates;
static void release_gate(AVar *v) {
  v->gates_flow = 0;
  resume_walk((EntrySet *)v->contour, v->var ? v->var->def : nullptr);
}

// ifa/186: push v's current `out` to every AVar it flows to.
void update_in(AVar *v, AType *t);
static void push_forward(AVar *v) {
  Vec<AVar *> fwd;
  for (AVar *vv : v->forward) if (vv) fwd.add(vv);
  if (fwd.n > 1) qsort_by_id(fwd);
  for (AVar *vv : fwd) update_in(vv, v->out);
}

// Shared out-change propagation tail for update_in /
// flow_var_type_permit / flow_var_permit_pred (survey S1):
// enqueue dependent sends, resume any IF blocked on this AVar
// (add_pnode_constraints stops its CFG walk at a bottom-typed
// condition and relies on this re-enqueue), and push the new
// `out` forward. The permit variants historically re-implemented
// this tail and omitted the IF resume.
static void propagate_out_change(AVar *v) {
  if (!v->dirty) {
    v->dirty = 1;
    ++fa->dirty_avar_count;
  }
  for (AVar *vv : v->arg_of_send.asvec) {
    if (!vv->in_send_worklist) {
      vv->in_send_worklist = 1;
      fa->send_worklist.enqueue(vv);
    }
  }
  // The gated send produced a value: resume the walk past it.
  if (v->gates_flow && v->out != fa->type_world.bottom_type) release_gate(v);
  if (v->gates_narrowed_if)
    if (Vec<PNode *> *ps = narrowed_if_gates.get(v))
      for (PNode *p : *ps) resume_walk((EntrySet *)v->contour, p);
  if (v->is_if_arg) {
    // A global AVar can be an if-arg too (e.g. the `True`
    // constant conditioning a top-level `while True:` —
    // issues/005). Its contour is the distinguished
    // `fa->global_es` (see GLOBAL_CONTOUR in fa.h), a real
    // EntrySet whose `in_es_worklist` is permanently 1, so
    // this deref is safe and the enqueue self-suppresses —
    // sound, since the global contour has no per-ES state
    // to re-analyze.
    // issues/175: resume at the IFs testing it, not the whole contour.
    EntrySet *es = (EntrySet *)v->contour;
    if (!es->walked.n || !es->fun || !v->var)
      resume_walk(es, nullptr);
    else if (Vec<PNode *> *ifs = ifs_testing(es->fun, v->var))
      for (PNode *p : *ifs) resume_walk(es, p);
  }
  // Issue 035: forward is an open-hash set — cascading update_in
  // in bucket (heap-layout) order lets the constant-cap's
  // order-sensitive union reach different fixpoints run to run.
  if (fa->defer_flow) {
    if (!v->in_flow_worklist) {
      v->in_flow_worklist = 1;
      fa->flow_worklist.enqueue(v);
    }
    return;
  }
  push_forward(v);
}



void update_in(AVar *v, AType *t) {
  AType *tt = type_union(v->in, t);
  if (tt != v->in) {
    assert(tt && tt != fa->type_world.top_type);
    v->in = tt;
    if (v->restrict) tt = type_intersection(v->in, v->restrict);
    if (v->restrict_pred != RP_None) tt = apply_restrict_pred(v, tt);
    if (v->num_coerce) tt = type_coerce_numeric_constants(tt, v->num_coerce);
    if (v->widen_constants)
      for (CreationSet *cs : tt->sorted)
        if (cs->sym->is_constant && cs->sym->type) tt = type_union(tt, make_abstract_type(cs->sym->type));
    if (tt != v->out) {
      assert(tt != fa->type_world.top_type);
      v->out = tt;
      propagate_out_change(v);
    }
  }
}

void update_gen(AVar *v, AType *t) {
  if (v->gen) {
    AType *tt = type_union(v->gen, t);
    if (tt == v->gen) return;
    v->gen = tt;
  } else
    v->gen = t;
  update_in(v, v->gen);
}

// The invariant every consumer of the flow graph relies on is
// `b->in >= a->out` for each link a -> b. Returning early when the link
// already exists breaks it: the link is created once, at whatever moment
// the constraint generator first ran, and if `a` was empty then, the
// re-assert is skipped forever after -- `propagate_out_change` only
// pushes on a CHANGE to `a->out`, so a value that arrived in between is
// never delivered. Measured on ifa/issues/100's exception repro: a
// bound-method closure's captured-receiver slot sat at `in = {}` while
// its feeder held a concrete type and the link was present, so
// `partial_application` dispatched with an empty `self`, pattern_match
// found nothing, and the call went NOTYPE. Re-assert unconditionally --
// `update_in` is a no-op when nothing changes, so this costs a union
// test on an already-established edge.
static void flow_var_to_var(AVar *a, AVar *b) {
  if (a == b) return;
  if (!a->forward.set_in(b)) {
    a->forward.set_add(b);
    b->backward.set_add(a);
  }
  update_in(b, a->out);
}

void flow_vars(AVar *v, AVar *vv) {
  if (v->lvalue) {
    if (vv->lvalue) {
      flow_var_to_var(v, vv);
      flow_var_to_var(vv->lvalue, v->lvalue);
    } else {
      flow_var_to_var(v, vv);
      flow_var_to_var(vv, v->lvalue);
    }
  } else {
    if (vv->lvalue) {
      flow_var_to_var(v, vv);
      flow_var_to_var(vv->lvalue, v);
    } else
      flow_var_to_var(v, vv);
  }
}

void flow_vars_assign(AVar *rhs, AVar *lhs) {
  flow_var_to_var(rhs, lhs);
  if (lhs->lvalue) flow_var_to_var(rhs, lhs->lvalue);
}


static bool cs_elem_irrepresentable(CreationSet *cs);  // ifa/133: defined with route 4
static int cs_live_defs(CreationSet *cs);  // ifa/168: defined with route 4
// ifa/133: turn an ELEMENT demand into a demand to split the CreationSet by
// SETTERS. Route 4 already takes the element demand but partitions by
// assign-set signature; split_css partitions by who WRITES, which is the
// distinction an irrepresentable element names. Its candidates came only
// from setter confluences, so the demand never reached it.











// ifa/133: PYC_CONFDEMAND (stage 1 kept only confluences that were a
// demand -- an irrepresentable union, mode 2 also a violation or a >1-target
// send, mode 3 the backward closure of those) was DELETED by ifa/146 on
// 2026-10-15. Every mode failed to compile all 77 corpus programs (sweeps
// check__PYC_CONFDEMAND_{1,2,3}__e254f017+dcb2b1b0): stage 1 confluences
// are also what separates dispatch and precision, which the probe dropped.
// ifa/133 probe: where do CreationSets actually come from? One counter per
// creation_point route, dumped by IFA_DBG_CSROUTES at convergence.
// ifa/133 counters live with the flag definition below
static cchar *dbg_cs_route = nullptr;      // ifa/issues/055: which reuse route fired
static cchar *dbg_cs_route_want = getenv("IFA_DBG_CSROUTE");

// issue 045's test, factored out: is `s` (or the class it aliases) a
// clone_methods_per_cs class? Their instances must stay per-contour --
// the per-constant contours exist exactly to give each constant binding
// its own instance CreationSet. Both the split-parent route and the mold
// route already spell this out inline; the dcpa1 route needs it too.
static bool is_clone_methods_per_cs(Sym *s) {
  Sym *cmc = s->clone_methods_per_cs ? s : (s->type ? unalias_type(s->type) : 0);
  return cmc && cmc->clone_methods_per_cs;
}

static void feed_export_formals(CreationSet *cs);  // ifa/issues/212

bool is_tuple_sym(Sym *s) {
  return s && (s == sym_tuple || (sym_tuple && sym_tuple->specializers.set_in(s)));
}

bool is_tuple_instance_cs(CreationSet *cs) {
  if (!cs || !is_tuple_sym(cs->sym)) return false;
  return !(cs->sym->self && cs->creation_var && cs->creation_var->sym == cs->sym->self);
}

CreationSet *creation_point(AVar *v, Sym *s, int arity) {
  dbg_cs_route = nullptr;
  CreationSet *cs = v->cs_map ? v->cs_map->get(s) : 0;
  // ifa/133: `v->contour` is an EntrySet OR a CreationSet -- `Lfound` below
  // checks `v->contour_is_entry_set` before casting and this did not, so on
  // a CS-contoured AVar every `es->...` read below read a CreationSet
  // through an EntrySet pointer. The split-parent route now reads a second
  // field (`split_origin`), which makes the type error reachable rather
  // than merely latent.
  EntrySet *es = v->contour_is_entry_set ? (EntrySet *)v->contour : nullptr;
  if (cs) {
    assert(cs->sym == s);
    dbg_cs_route = "cs_map"; ++census.cs_route_count[kR_cs_map];
    goto Lfound;
  }
  // Closures stay per creation point: partial_application assumes a
  // closure CreationSet has exactly one def (fa.cc `cs->defs.n == 1`).
  if (s == sym_closure) goto Lunique;
  // ifa/074: an EntrySet split must not split a CreationSet. A creation
  // point in a split child is the same site as its parent's, so it joins
  // the CS the parent's creation point is in -- which is not the sym's
  // root once a demand has split that CS off. Sending it to the root
  // (the dcpa1 route below, which used to run first) re-raised the demand
  // that had already separated it, and `CS_DEF_PART` answered with a FRESH
  // CS, a new type, and another ES split: one contour level per pass on
  // tests/deepcopy_recursive_nested_growth.py. The CS keeps the new
  // creation point until a demand on the CS itself separates it.
  if (csparentfirst_enabled() && es && v->var && (es->split || es->split_origin)) {
    static bool dbg_pf = getenv("IFA_DBG_PARENTFIRST") != nullptr;
    Sym *cmc = s->clone_methods_per_cs ? s : (s->type ? unalias_type(s->type) : 0);
    if (!(cmc && cmc->clone_methods_per_cs)) {
      EntrySet *parent = es->split ? es->split : (eslineage_enabled() ? es->split_origin : nullptr);
      for (int hops = 0; parent && hops < 32; ++hops) {
        AVar *oldv = make_AVar(v->var, parent);
        cs = oldv->cs_map ? oldv->cs_map->get(s) : 0;
        if (cs) {
          assert(cs->sym == s);
          dbg_cs_route = "split_parent"; ++census.cs_route_count[kR_split_parent];
          if (dbg_pf)
            fprintf(stderr, "[parentfirst] p=%d fun=%s sym=%s es=%d -> cs=%d\n", analysis_pass,
                    (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
                    s->name ? s->name : "?", es->id, cs->id);
          goto Lfound;
        }
        if (!eslineage_enabled()) break;
        EntrySet *next = parent->split ? parent->split : parent->split_origin;
        if (next == parent) break;
        parent = next;
      }
    }
  }
  // ifa/128 start-merged route, for a creation point with no split parent
  // (the ifa/074 route above answers first when there is one). BEFORE the
  // mold route: it answers "which of this site's contours
  // should this be", a question that does not arise when a sym has one
  // contour. Takes the FIRST creator, which is the unsplit root --
  // `new CreationSet(cs)` appends, so splits never displace it. Start
  // merged, separate on evidence.
  // Mode 2 excludes `tuple`. Not a concession to make a suite pass: a
  // tuple's ARITY is observable (len, unpacking, indexing) and its content
  // is per-INDEX in `cs->vars` with the element channel deliberately left
  // bottom (ifa/104), so arity and position are part of the tuple's TYPE,
  // not provenance. Setter-equivalence splitting cannot express them, so
  // one contour per `tuple` sym merges positional slots that no demand
  // test can separate again. Measured: 11 of the 49 mode-1 suite failures
  // are tuple arity/position.
  // ifa/issues/045: instances of a clone_methods_per_cs class MUST stay
  // per-contour -- the per-constant contours exist exactly to give each
  // constant binding its own instance CreationSet. The split-parent route
  // (`Lno_split_parent` below) and the mold route both already refuse these;
  // the dcpa1 route did not, which is a gap in the route rather than in the
  // invariant. Measured (ifa/135): with the prototype excluded, the route
  // merged `range`'s per-constant instances and `empty_list_print` lost the
  // types on its empty list's `__str__` loop -- the exact failure issue 040
  // filed and 045 fixed.
  // ifa/128, RE-TESTED 2026-09-11 and the exclusion CONFIRMED. The stated
  // reason predates ifa/132/139/141's arity guard below, so it looked
  // obsolete -- the guard already refuses to merge a 2-tuple with a
  // 3-tuple or with an unknown-arity container, leaving only POSITION.
  // Dropping the exclusion was measured on one binary, env toggled:
  //
  //   flag arm                 cfail  2   container CS 2406
  //   flag arm + tuple merge   cfail 12   container CS 1806
  //
  // -25% contours for TEN corpus programs (dijkstra2 kmeanspp msp_ss
  // othello pygmy quameon sudoku4 sudoku5 plcfrs voronoi2). Position is
  // real: two arity-2 tuples `(int, str)` and `(str, int)` merge their
  // positional slots and no demand test separates them again.
  //
  // The pyc suite is NEUTRAL across that change -- identical failures with
  // and without -- so it has NO coverage for tuple positional merging.
  // Anyone re-testing this will get a green suite and a corpus that loses
  // ten programs.
  // `>= 2`, not `== 2`: with exact equality any nonzero value that is not
  // precisely 2 -- PYC_CSDCPA1=3, or a typo -- fell through to mode 1's
  // tuple merging, the configuration measured directly above at TEN lost
  // corpus programs. Nothing documents a mode 3, so the failure would have
  // been silent and would have looked like "more merging" rather than like
  // a regression. Mode 1 is the only one that merges tuples, so the test
  // belongs on it.
  // issues/220: an instance of a tuple subclass is a tuple here too (its
  // prototype is not, and is handled as any class's below).
  if (csdcpa1_enabled() &&
      !(csdcpa1_enabled() >= 2 &&
        (s == sym_tuple || (is_tuple_sym(s) && !(v->var && s->self && v->var->sym == s->self)))) &&
      !is_clone_methods_per_cs(s)) {
    // ifa/135: a class's PROTOTYPE is not an instance of it, and must not
    // share its contour.
    //
    // `S1(11)` lowers to the __new__-synthesized `clone(proto, t)` whose
    // source is `cls->self` (issue 078, python_ifa_build_syms.cc:2744) --
    // so the prototype object and every instance carry the SAME class Sym.
    // structural_assignment's own comment (below, ~fa.cc:2834) already
    // states the trap: "cs->sym is the CLASS Sym, identical for the
    // prototype and for every other instance of the same class". This
    // route is keyed on exactly that Sym, so without the test it hands
    // instances the prototype's CreationSet.
    //
    // What that costs, measured on ifa/135's 9-line reproducer: the
    // prototype takes no field writes and the instances do, so `split_css`
    // separates them again a few passes later -- leaving the prototype
    // contour ALIVE with a def and a promoted-but-unwritten field, where
    // at the default it simply dies. It then reaches use sites inside the
    // union, `determine_basic_clones` correctly refuses to make an empty
    // var equivalent to a typed one, and the read blind-casts across two
    // clones whose member widths differ.
    //
    // This is a TYPE distinction, not provenance: a prototype is never
    // reachable from Python source and is a different object from any
    // instance. The route already excludes `s->abstract_type->v[0]` for
    // the same kind of reason. Identified structurally through
    // `creation_var`, never by name.
    const bool making_proto = v->var && s->self && v->var->sym == s->self;
    for (CreationSet *x : s->creators)
      if (x && !(s->abstract_type && x == s->abstract_type->v[0])) {
        const bool x_is_proto = x->creation_var && s->self && x->creation_var->sym == s->self;
        if (x_is_proto != making_proto) {
          // ifa/135 probe: which syms does the prototype split actually
          // separate? Absence of a skip means the rule is inert for that
          // class, so this distinguishes "the rule fired here" from "the
          // rule is merely enabled".
          if (getenv("IFA_DBG_PROTOSPLIT"))
            fprintf(stderr, "[protosplit] p=%d sym=%s skip cs=%d (x_proto=%d making_proto=%d)\n", analysis_pass,
                    s->name ? s->name : "?", x->id, x_is_proto ? 1 : 0, making_proto ? 1 : 0);
          continue;
        }
        // ifa/132: ARITY PARTICIPATES IN IDENTITY. A record-able
        // container's arity fixes its C layout (a struct of exactly
        // `vars.n` fields), so a contour whose creation points agree on a
        // different arity cannot represent this one -- merging them gives
        // `len()` a folded constant that is wrong for one of them. This is
        // a TYPE distinction, not provenance: arity is observable through
        // len, unpacking and indexing.
        //
        // A CS that has already lost its static arity absorbs any, because
        // it is on list layout and reads its length at runtime -- the
        // unknown-arity case, and the only one where merging arities is
        // representable.
        // ifa/139: the guard has to reject an UNKNOWN incoming arity too.
        // Written as `arity >= 0 && ...` it only fired when the new creation
        // point had a known arity, so a runtime-length container joined a
        // fixed-arity CreationSet unchecked -- and that merge is exactly as
        // unrepresentable as a 2-vs-3 one, because the CS keeps its record
        // layout (`vars.n` fixed) while now also holding a list whose length
        // is not known until run time.
        //
        // Measured on `tests/builtins.py`: `[' '] * len("foobar")` produces a
        // str list in `list.__mul__` with arity -1, which joined cs=996 --
        // the arity-3 CreationSet of `[1,2,3]`, `[1,0,3]`, `[0,2,0]`,
        // `[0,0,0]`. The result carries `vars=3 (int64)` AND `elem=str`, so
        // `all(iterable)`'s loop variable unions int64 and str.
        //
        // The reverse direction stays as ifa/132 wrote it: a candidate that
        // has ALREADY lost its static arity is on list layout and reads its
        // length at run time, so merging any arity into it is representable.
        // PYC_ARITYSTRICT=0 restores the pre-ifa/139 form, for attributing
        // a regression to this clause rather than guessing at it.
        static int aritystrict = -1;
        if (aritystrict < 0) {
          cchar *av = getenv("PYC_ARITYSTRICT");
          aritystrict = av ? atoi(av) : 1;
        }
        if (aritystrict) {
          // ifa/141: `static_arity == -1` means "no arity recorded YET",
          // NOT "known to vary". Only `no_static_arity` means the latter,
          // and only it justifies absorbing any arity (ifa/132: such a CS
          // is on list layout and reads its length at run time).
          //
          // ifa/139 declined a mismatch only when the CANDIDATE already had
          // a fixed arity, so a CreationSet minted with -1 still accepted
          // anything -- and `make_kind` then fixed its arity from whichever
          // joiner arrived first. Measured on rdb:
          //
          //   p=0 es=68  -> cs=1260 via MINT    (getslice's merge, arity -1)
          //   p=0 es=87  -> cs=1260 via dcpa1   (an arity-3 literal joins)
          //
          // leaving `cs=1260 vars=3 arity=3 elem= str` -- a three-int list
          // literal carrying a `str` element, which surfaces as
          // `'v' has mixed basic types:( int64 str )` at rdb.py:244.
          //
          // So the test is simply "arities agree", with `no_static_arity`
          // the one exemption.
          // ifa/160: LETTING AN ARITY-ZERO CONTAINER JOIN WAS TRIED AND IS
          // WRONG. shedskin has no arity in its list type -- for `p = []`,
          // `p = [x]`, `p == []` it gives BOTH literals `list<__ss_float>` --
          // so the obvious move is to let arity 0 join another arity here and
          // let `make_kind`'s existing `no_static_arity` net drop the result
          // to LIST layout.
          //
          // It fixes the shapes with one other list (a 6-line `p == []` repro,
          // `[x] + p`, `[x][:]`) and does NOT fix the real case, because the
          // join is by arity-compatibility and picks whichever creator comes
          // first -- not the list the empty literal is compared against.
          // Measured on the minimal dict-mediated repro
          // (`tests/empty_list_compare_via_dict.py`):
          //
          //   cs=1035 vars=1 defs=6 no_arity=1 elem=           <- the six []s went HERE
          //   cs=987  vars=1 defs=1 no_arity=1 elem= float64   <- the list they meet
          //
          // Six empty literals merged into a contour whose element is still
          // bottom, while the one carrying `float64` sits beside it. shedskin's
          // unification is TYPE-driven; joining by arity is not unification,
          // and an empty literal has no element for any amount of merging to
          // find. See ifa/160.
          if (!x->no_static_arity && x->static_arity != arity) continue;
        } else {
          if (arity >= 0 && x->static_arity >= 0 && x->static_arity != arity && !x->no_static_arity) continue;
        }
        cs = x;
        dbg_cs_route = "dcpa1"; ++census.cs_route_count[kR_dcpa1];
        goto Lfound;
      }
  }
  // `es` may be the distinguished global contour (fa->global_es);
  // its `split` is always null, so the split-lookup below
  // naturally no-ops for globals.
  //
  // ifa/issues/045: instances of clone_methods_per_cs classes must
  // NOT reuse the split parent's CS -- distinct per-constant
  // contours exist precisely to give each constant binding its own
  // instance CS (issue 040: both range(0,0) and range(0,2) contours
  // funneled into ONE range CS through this reuse, merging the i/j
  // field constants the hard per-constant ES split had separated).
  {
    Sym *cmc = s->clone_methods_per_cs ? s : (s->type ? unalias_type(s->type) : 0);
    if (cmc && cmc->clone_methods_per_cs) goto Lno_split_parent;
  }
  // ifa/issues/055 HISTORY. What used to live here was the reverse of what
  // lives here now, and the reversal is the point.
  //
  // The old default made "the CreationSet follow the EntrySet split": a
  // split child did NOT inherit its parent's instance CS but minted a fresh
  // one. It was introduced because inheritance made `set.difference`'s
  // `r = set()` a single CreationSet across all three of that function's
  // contours -- the int one, the str one, and the chained one -- forcing
  // that CS's element to `int64|str`; since the chained contour takes it as
  // receiver AND returns it, the CS fed itself, and the splitter chased the
  // symptom to the pass cap (146 <-> 149 EntrySets, period 2).
  //
  // That demand is real. Multiplying CreationSets with every EntrySet split
  // is not the way to serve it -- it is structural splitting, forbidden by
  // the opening rule -- and the finer stages now present separate those
  // contours on demand instead. `tests/dict_pair_swap_setdiff_nonconvergence.py`
  // covers the original repro and passes without it.
  // ifa/146 A, 2026-09-08: `PYC_CSSPLIT` REMOVED, and with it the default
  // it selected.
  //
  // The flag chose between two behaviours here, and the guard reads
  // backwards on a first pass, so state it plainly: this block REUSES the
  // split parent's CreationSet. At the old default (`cssplit = 1`) it was
  // SKIPPED, so a split EntrySet fell through and MINTED A FRESH
  // CreationSet -- i.e. the CreationSet followed the EntrySet split, by
  // construction, on the default path. That is precisely what the project's
  // opening rule forbids: "a contour is NEVER split because a surrounding
  // contour was split." CLAUDE.md has named it as a live violation
  // throughout.
  //
  // The demand it served was real -- it fixed ifa/055's non-convergence by
  // letting `set`/`dict` instances separate where `clone_methods_per_cs`
  // could not reach them -- but a structural multiplication is the wrong
  // mechanism for it, and the finer stages now present (TYPE_CONFLUENCE,
  // SETTER, CS_DEF_PARTITION and the ladder) separate those contours on
  // demand instead.
  //
  // Measured on removal (i.e. always reusing the parent), corpus, default
  // arm:
  //
  //   container CreationSets   3713 -> 2762   (-26%)
  //   linalg  ess 1593 -> 617, css 4433 -> 1551, container 210 -> 49
  //   chess   ess 1591 -> 686, css 6433 -> 2301, container 169 ->  62
  //   sudoku5 COMPILE-FAIL -> runs
  //   rdb     run:1 -> COMPILE-FAIL          (the one regression)
  //   chull   run:1 -> run:139               (broken either way)
  //   pyc suite 313 passed / 0 failed, unchanged
  //
  // Three `fa-converge` goldens gain one pass each; that is the cost of not
  // pre-splitting and is what the change is about, so they are re-blessed.
  // ifa/133: this route is the answer to "an EntrySet split must not
  // MULTIPLY CreationSets" (CLAUDE.md names it as a live violation). A
  // contour split off `parent` inherits `parent`'s creation-point ->
  // CreationSet mapping, so the same allocation site keeps the same data
  // contour instead of minting a fresh one per (site x contour).
  //
  // It read `es->split`, which `clear_splits()` zeroes at the top of EVERY
  // pass -- so the inheritance worked only on the pass the split happened,
  // and from the next pass on every creation point in the product minted
  // anew. `split_origin` is the same parent recorded durably, so the
  // mapping now survives, which is what the decision table has to mean on
  // the CS side. Walk the chain: a product of a product should inherit
  // from the nearest ancestor that has a mapping, not only its immediate
  // parent.
  {
    EntrySet *parent = es ? (es->split ? es->split : nullptr) : nullptr;
    if (!parent && es && eslineage_enabled()) parent = es->split_origin;
    if (parent) ++census.esl_reached;
    census.route_saw_split = es ? (es->split ? es->split->id : -1) : -2;
    census.route_saw_origin = es ? (es->split_origin ? es->split_origin->id : -1) : -2;
    bool found_here = false;
    for (int hops = 0; parent && hops < 32; ++hops) {
      AVar *oldv = make_AVar(v->var, parent);
      cs = oldv->cs_map ? oldv->cs_map->get(s) : 0;
      if (cs) {
        assert(cs->sym == s);
        dbg_cs_route = "split_parent"; ++census.cs_route_count[kR_split_parent];
        ++census.esl_hit; found_here = true;
        if (hops) ++census.esl_walk;
        goto Lfound;
      }
      if (!eslineage_enabled()) break;
      EntrySet *next = parent->split ? parent->split : parent->split_origin;
      if (next == parent) break;
      parent = next;
    }
    if (!found_here && es && (es->split || es->split_origin)) ++census.esl_decline;
  }
  // ifa/issues/129 step 2: a `creators` reuse route stood here and was
  // DEAD -- `if (nvars != -1 || x->vars.n != nvars) continue;` continues
  // on every iteration (nvars == -1 makes the second test always true,
  // nvars != -1 makes the first). Dead since IFA 0.6, the commit that
  // first published this file, so it never selected a CreationSet in the
  // history of the code and `nvars` had no consumer but this loop.
  //
  // Deleted rather than repaired, because both repairs are whole-program
  // merges and neither is the reuse a demand-driven splitter wants:
  //
  //   `&&`  with nvars == -1 (every caller but make_kind) it takes the
  //         FIRST creator of the sym unconditionally -- one CreationSet
  //         per class for the whole program.
  //   `==`  ("no arity asked for -> skip this route") narrows it to
  //         make_kind, but then fuses every record CS of one sym and
  //         arity program-wide, which is exactly the per-position
  //         precision ifa/issues/104 depends on tuples keeping.
  //
  // The reuse this route gestures at is real -- shedskin's
  // `ifa_class_types`/`classes_nr` index, which MOVES an allocation site
  // onto an existing contour whose deduced element types agree. That is
  // keyed on the converged CONTENT, not on arity, and it is 129 step 3
  // route 6.
Lno_split_parent:;
  // ifa/128, 2026-09-12: the cselem and csshape routes that stood here
  // (PYC_CSELEM modes 1-3) answered "which of this site's CONTOURS should
  // this be", a question that exists only when identity is (allocation site
  // x contour); the dcpa1 route above makes it void. Each decided at MINT
  // time, before the receiver's element exists (402 of 795 such mints never
  // acquired a shape), which is why mode 3 was suite-clean and still
  // regressed `rdb`. Deleted with their canon, rejoin and resplit (ifa/146).
  // ifa/issues/101 direction 2: the mold fallback (see csmold_enabled).
  // Last resort before minting -- every earlier path (cs_map memo, split
  // parent inheritance) has already declined. clone_methods_per_cs
  // classes are excluded: issue 045 established that their instances
  // MUST stay per-contour, since the per-constant contours exist exactly
  // to give each constant binding its own instance CS.
  //
  // ifa/issues/105, MODE 3: the mold must not undo a SPLIT. PYC_CSSPLIT=1
  // (ifa/055, default) exists so that "the CreationSet follows the
  // EntrySet split"; handing a split CHILD the mold its parent already
  // owns puts both contours back on one container instance and defeats
  // exactly that. The two defaults were added a day apart and the mold,
  // being later in creation_point, silently wins.
  //
  // Measured on a chain of four nested copy.deepcopy calls: SEVEN split
  // children of list.__deepcopy__ took the mold (every csmold hit in the
  // run had a non-null es->split), and the shared `r` came back with
  // element type {list<itself>, int64, int64, list, int64} -- both
  // self-referential and container/scalar mixed. Three copies is clean,
  // four is not, and PYC_CSMOLD=0 makes every level monomorphic again.
  {
    // Block-scoped: the forward gotos above may not jump past an
    // initialization, so these cannot live at function scope.
    int mold = csmold_enabled();
    bool split_child = v->contour_is_entry_set && es && es->split;
    bool eligible = mold && (mold == 2 || s->element) && !(mold == 3 && split_child);
    if (eligible && s != sym_closure && v->var) {
      Sym *cmc0 = s->clone_methods_per_cs ? s : (s->type ? unalias_type(s->type) : 0);
      if (!(cmc0 && cmc0->clone_methods_per_cs)) {
        for (CreationSet *x : s->creators)
          if (x && x->creation_var == v->var && !(s->abstract_type && x == s->abstract_type->v[0])) {
            if (getenv("IFA_DBG_CSMOLD"))
              fprintf(stderr, "[csmold] p=%d sym=%s var=%s es=%d split=%d -> reuse cs=%d\n", analysis_pass,
                      s->name ? s->name : "?", v->var->sym->name ? v->var->sym->name : "?", es ? es->id : -1,
                      split_child ? es->split->id : -1, x->id);
            cs = x;
            dbg_cs_route = "csmold"; ++census.cs_route_count[kR_csmold];
            goto Lfound;
          }
      }
    }
  }
Lunique:
  // new creation set
  if (getenv("IFA_DBG_CSMINT"))
    fprintf(stderr, "[csmint] p=%d sym=%s varid=%d varsym=%d var=%s es=%d split=%d parent_had=%d closure=%d cmc=%d\n",
            analysis_pass, s->name ? s->name : "?", v->var ? v->var->id : -1,
            (v->var && v->var->sym) ? v->var->sym->id : -1,
            v->var && v->var->sym && v->var->sym->name ? v->var->sym->name : "?",
            es ? es->id : -1, (es && es->split) ? es->split->id : -1,
            (es && es->split) ? (make_AVar(v->var, es->split)->cs_map ? 1 : 0) : -1, s == sym_closure ? 1 : 0,
            (s->clone_methods_per_cs || (s->type && unalias_type(s->type)->clone_methods_per_cs)) ? 1 : 0);
  // ifa/133 probe: a MINT inside a contour that HAS a parent is the
  // "an ES split multiplies CreationSets" case -- the creation point could
  // have inherited the parent's binding and did not.
  if (es && (es->split || es->split_origin)) {
    ++census.mint_in_child;
    if (getenv("PYC_ASSERT_MINT")) {
      fprintf(stderr,
              "[MINT-IN-CHILD] p=%d es=%d fun=%s var=%s sym=%s | AT ROUTE split=%d origin=%d | NOW split=%d origin=%d\n",
              analysis_pass, es->id,
              (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
              (v->var && v->var->sym && v->var->sym->name) ? v->var->sym->name : "(anon)",
              s->name ? s->name : "?", census.route_saw_split, census.route_saw_origin,
              es->split ? es->split->id : -1, es->split_origin ? es->split_origin->id : -1);
    }
    EntrySet *par = es->split ? es->split : es->split_origin;
    AVar *ov = make_AVar(v->var, par);
    if (!ov->cs_map || !ov->cs_map->get(s)) ++census.mint_child_novar;
    if (is_clone_methods_per_cs(s)) ++census.mint_child_cmc;
  }
  dbg_cs_route = "MINT"; ++census.cs_route_count[kR_MINT];
  cs = new CreationSet(s);
  cs->creation_var = v->var;  // the mold route and the prototype test read this
  if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
  s->creators.add(cs);
  // issues/220: a tuple subclass's `has` is its class's members, which an
  // instance does not hold as positions; make_kind fills the elements.
  if (!is_tuple_instance_cs(cs))
  for (Sym *h : s->has) {
    assert(h->var);
    AVar *iv = unique_AVar(h->var, cs);
    add_var_constraint(iv);
    cs->vars.add(iv);
    if (h->name) cs->var_map.put(h->name, iv);
  }
Lfound:
  if (dbg_cs_route_want && s->name && !strcmp(s->name, dbg_cs_route_want))
    fprintf(stderr, "CSROUTE p=%d sym=%s var=%s varid=%d fun=%s fid=%d es=%d split=%d -> cs=%d via %s\n", analysis_pass, s->name,
            v->var && v->var->sym && v->var->sym->name ? v->var->sym->name : "?", v->var ? v->var->id : -1,
            (es && es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
            (es && es->fun) ? es->fun->sym->id : -1, es ? es->id : -1,
            (es && es->split) ? es->split->id : -1, cs ? cs->id : -1, dbg_cs_route ? dbg_cs_route : "?");
  if (!v->cs_map) v->cs_map = new CSMap;
  v->cs_map->put(s, cs);
  cs->defs.set_add(v);
  if (v->contour_is_entry_set) ((EntrySet *)v->contour)->creates.set_add(cs);
  update_gen(v, make_AType(cs));
  // ifa/issues/212. Not the class's prototype (`Sym::self`, which holds its
  // class attributes): it is a CreationSet of the class but no instance of
  // it, and nothing hands it to C.
  if (fa->export_object_formals.n && !(s->self && v->var && v->var->sym == s->self)) feed_export_formals(cs);
  return cs;
}


















static void fill_rets(EntrySet *es, int n) {
  es->fun->rets.fill(n);
  es->rets.fill(n);
  for (int i = 0; i < n; i++)
    if (!es->rets[i]) {
      if (!i)
        es->rets[i] = make_AVar(es->fun->sym->ret->var, es);
      else {
        if (!es->fun->rets[i]) {
          Var *v = new Var(es->fun->sym->ret);
          es->fun->rets[i] = v;
          es->fun->fa_all_Vars.add(v);
        }
        es->rets[i] = make_AVar(es->fun->rets.v[i], es);
      }
    }
}







// ifa/issues/074 (IFA_DBG_INCOMPAT): which CLAUSE of the compatibility
// test separates edges from contours. The `rets` clause compares the
// CALLER's return-destination types -- which are downstream of what this
// very contour returns, so a contour's identity partly depends on its own
// result. If that clause is doing the work, the naming is circular by
// construction.
// ifa/issues/074: of the stage-1 splits that actually fire, how many were
// triggered by a FORMAL confluence versus a RETURN-VALUE confluence.
// ifa/issues/133: CreationSets whose contour carried a type confluence
// that stage 1 cannot act on -- `split_ess_for_type` only knows how to
// split an ENTRYSET, so a confluence sitting on a CreationSet contour hit
// its `else` and was counted and dropped. Its log line said "passes to
// stage2", but stage 2 (`split_css`) is fed `setter_starters`, an entirely
// different population, so nothing ever consumed these. Stashed here and
// drained by `split_css_by_defs` as the pass's last rung. Reset per pass
// in `run_split_stages`.
static Vec<CreationSet *> tc_cs_dropped;
// issues/128: receivers of a MIXED field write -- some CreationSets in the
// union already have the field, some do not. That is a DEMAND: something
// observed a distinction (this class has it, that one does not) and could
// not proceed without inventing the field on the ones that do not.
//
// The write STILL PROMOTES, deliberately. Dropping it was measured and is
// not sound: it fixes `chull` and breaks `richards`, whose union is real and
// whose field is legitimately attested only by such a write. The demand is
// additive -- separate the receiver so the write lands on the right class --
// and the spurious promotions then stop being re-derived once `has` is
// recomputed per pass.
//
// Per-pass, like tc_cs_dropped: an imprecise early pass must not leave a
// standing demand behind.
// issues/128 step 3. Keyed so a transfer function re-run with growing
// types records a write once; its classes are read from obj->out later.
static std::set<std::pair<AVar *, std::string>> field_writes_seen;
static std::vector<std::pair<AVar *, cchar *>> field_writes;
void record_field_write(AVar *obj, cchar *name) {
  if (!obj || !name) return;
  if (field_writes_seen.insert({obj, name}).second) field_writes.push_back({obj, name});
}

// How many (contour, formal) positions a demand has ever set. Zero on most
// programs, and these predicates sit in the edge-grouping inner loops, so the
// lineage walk is skipped entirely until the first nomination.
static int const_demand_positions = 0;
// ifa/151: does contour `es` keep constants apart at formal `p`? Yes when
// the formal carries the frontend annotation (`__pyc_clone_constants__`),
// or when a demand set the position on this contour or on any contour it
// was split from -- the bit rides the durable `split_origin` lineage so a
// product keeps what its parent was asked for.
bool es_wants_constants(EntrySet *es, MPosition *p) {
  if (!es || !p) return false;
  AVar *av = es->args.get(p);
  if (av && av->var && av->var->sym && av->var->sym->clone_for_constants) return true;
  if (!const_demand_positions) return false;
  int depth = 0;
  for (EntrySet *x = es; x && depth < 10000; x = x->split_origin, depth++) {
    if (x->const_positions.in(p)) return true;
    if (x->split_origin == x) break;
  }
  return false;
}
bool es_wants_any_constants(EntrySet *es) {
  if (!es) return false;
  if (es->fun && es->fun->clone_for_constants) return true;
  if (!const_demand_positions) return false;
  int depth = 0;
  for (EntrySet *x = es; x && depth < 10000; x = x->split_origin, depth++) {
    if (x->const_positions.n) return true;
    if (x->split_origin == x) break;
  }
  return false;
}
// ifa/223 (PYC_CONSTSITE): a constant demand that reached a SHARED callee
// downward, through one caller's call result, asks for constants only on the
// edges from that call site. `"visit_" + node.__class__.__name__` reaches
// str.__add__, which the whole program shares; keeping constants apart on
// every edge into it fanned it per literal pair across all 52 callers
// (shedskin: 97 contours) when only the visitor's site needed it. The demand
// decides WHETHER; the call site only names WHICH edges. Durable like
// `const_positions`, and rides the same `split_origin` lineage.
int constsite_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CONSTSITE"); e = v ? atoi(v) : 0; }
  return e;
}
static std::map<EntrySet *, std::map<MPosition *, std::set<PNode *>>> const_sites;
// Does a site demand at `p` on `es` (or its lineage) cover call site `pn`?
// With `pn` null: is there any site demand at `p` at all?
static bool es_site_wants_constants(EntrySet *es, MPosition *p, PNode *pn) {
  if (!es || !p || const_sites.empty()) return false;
  int depth = 0;
  for (EntrySet *x = es; x && depth < 10000; x = x->split_origin, depth++) {
    auto i = const_sites.find(x);
    if (i != const_sites.end()) {
      auto j = i->second.find(p);
      if (j != i->second.end() && (!pn || j->second.count(pn))) return true;
    }
    if (x->split_origin == x) break;
  }
  return false;
}
// Does contour `es` keep constants apart at `p` for EDGE `e`?
static bool es_wants_constants_edge(EntrySet *es, MPosition *p, AEdge *e) {
  if (es_wants_constants(es, p)) return true;
  return e && e->pnode && es_site_wants_constants(es, p, e->pnode);
}
// Does `es` hold an edge whose constant at `p` a site demand keeps apart?
static bool es_holds_site_demanded_edge(EntrySet *es, MPosition *p) {
  if (!es_site_wants_constants(es, p, nullptr)) return false;
  for (AEdge *e : es->edges)
    if (e && e->pnode && es_site_wants_constants(es, p, e->pnode)) return true;
  return false;
}

// The formal a value is bound to, if `av` is one of its contour's formals.
static MPosition *formal_position(AVar *av) {
  if (!av || !av->contour_is_entry_set || av->contour == GLOBAL_CONTOUR || !av->var) return nullptr;
  EntrySet *es = (EntrySet *)av->contour;
  form_MPositionAVar(x, es->args) if (x->value == av) return x->key;
  return nullptr;
}
// Only a DEMANDED position can make this true beyond the annotation, which
// callers test first; with no demand anywhere it is free.
static bool es_wants_constants_at(AVar *av) {
  if (!const_demand_positions) return false;
  MPosition *p = formal_position(av);
  if (!p) return false;
  EntrySet *es = (EntrySet *)av->contour;
  return es_wants_constants(es, p) || es_holds_site_demanded_edge(es, p);
}

// The type the splitter compares an edge's actual by: its ->type within the
// dispatch filter. Constants partition only at a formal whose contour wants
// them (es_wants_constants). ifa/169: they used to be kept everywhere,
// because the formal filter is the Matcher's dispatch filter, built from the
// RAW actuals -- so `{int64} ∩ {const 5}` handed back `{const 5}` and every
// split fanned per literal, with no demand for it.
static AType *edge_arg_type(AVar *a, AType *filter, bool keep_consts) {
  AType *t = type_intersection(a->out->type, filter);
  return keep_consts ? t : t->type;
}

static int edge_type_compatible_with_edge(AEdge *e, AEdge *ee, EntrySet *es, int fmark = 0) {
  assert(e->args.n && ee->args.n);
  for (MPosition *p : e->match->fun->positional_arg_positions) {
    AVar *e_arg = e->args.get(p), *ee_arg = ee->args.get(p);
    if (!e_arg || !ee_arg) continue;
    AType *etype = edge_arg_type(e_arg, e->match->formal_filters.get(p), es_wants_constants_edge(es, p, e));
    AType *eetype = edge_arg_type(ee_arg, ee->match->formal_filters.get(p), es_wants_constants_edge(es, p, ee));
    if (etype->n && eetype->n && etype != eetype) return ++census.ic_arg, 0;
  }
  if (e->rets.n != ee->rets.n) return ++census.ic_retn, 0;
  for (int i = 0; i < e->rets.n; i++) {
    if (ee->rets[i]->lvalue && e->rets.v[i]->lvalue) {
      if (ee->rets[i]->lvalue->out->type->n && e->rets.v[i]->lvalue->out->type->n &&
          ee->rets[i]->lvalue->out->type != e->rets.v[i]->lvalue->out->type)
        return ++census.ic_ret, 0;
    }
  }
  return 1;
}



static int edge_type_compatible_with_entry_set(AEdge *e, EntrySet *es, int fmark = 0) {
  // ifa/138: this used to `assert(e->args.n && es->args.n)`, and the
  // invariant does not hold. `set_entry_set` registers a new EntrySet in
  // `fun->ess` (fa.cc:1665) and only THEN fills `es->args`, from
  // `e->match->fun->positional_arg_positions` -- so an ES created by an edge
  // whose match has no positional arguments stays permanently argless while
  // still being a candidate in `find_best_entry_sets`. A later edge to the
  // same Fun WITH arguments then compares against it and trips the assert.
  // Measured on `tests/test_heapq.py` under PYC_CSDCPA1=2: `es=380
  // fun=__lt__ es->args.n=0` against an edge with `e->args.n=3`.
  //
  // Returning -1 (reject) rather than 0 is deliberate: `entry_set_compatibility`
  // treats 0 as merely "less compatible" (`val -= 4`) and would still be free
  // to pick this contour on score, binding a 3-argument edge to a contour
  // that never bound its formals. -1 is its only hard reject.
  if (!e->args.n || !es->args.n) {
    // Both empty is a genuine zero-argument shape with nothing to compare.
    if (!e->args.n && !es->args.n) return 1;
    return ++census.ic_arg, -1;
  }
  if (!es->split) {
    for (MPosition *p : e->match->fun->positional_arg_positions) {
      AVar *es_arg = es->args.get(p), *e_arg = e->args.get(p);
      if (!e_arg) continue;
      AType *etype = edge_arg_type(e_arg, e->match->formal_filters.get(p), es_wants_constants_edge(es, p, e));
      AType *stype = es_arg->out->type;
      if (etype->n && stype->n && etype != stype) return ++census.ic_arg, 0;
    }
    if (es->rets.n != e->rets.n) return ++census.ic_retn, 0;
    for (int i = 0; i < e->rets.n; i++) {
      if (es->rets[i]->lvalue && e->rets.v[i]->lvalue) {
        if (es->rets[i]->lvalue->out->type->n && e->rets.v[i]->lvalue->out->type->n &&
            es->rets[i]->lvalue->out->type != e->rets.v[i]->lvalue->out->type)
          return ++census.ic_ret, 0;
      }
    }
  } else {
    for (AEdge *ee : es->edges) if (ee) {
      if (!ee->args.n) continue;
      if (!edge_type_compatible_with_edge(e, ee, es, fmark)) return 0;
    }
  }
  return 1;
}

// ifa/issues/074 (detach-route reuse, PYC_HARDREUSE=2). A POSITIVE type
// match, as opposed to `edge_type_compatible_with_entry_set`'s "no
// conflict": that one only rejects when BOTH sides are non-empty
// (`etype->n && es_arg->out->type->n && ...`), so a contour whose
// argument types are unpopulated is trivially "compatible" -- issue
// 097's exact mechanism. On the detach route that is how mode 1 merged
// `defaultdict(int)` with `defaultdict(list)`: it reused an empty
// contour, which then accumulated both. Here every positional argument
// must be typed on BOTH sides and identical, and there must be at least
// one such argument, so reuse needs evidence rather than the absence of
// counter-evidence.
// `cs_granular` (PYC_HARDREUSE=3) compares the CreationSet sets rather
// than the type-level view. The type-level view is what defeats mode 2:
// `deep_copy_list`'s recursion levels are BOTH `list` (list-of-list vs
// list-of-int) and both defaultdicts are `defaultdict` -- type-identical
// at every positional argument, yet they must stay apart, which is
// precisely the separation the lexical display used to supply
// (issues/100). The CreationSets differ where the types do not.
static bool edge_type_identical_to_entry_set(AEdge *e, EntrySet *es, bool cs_granular) {
  if (!e->args.n || !es->args.n) return false;
  if (es->split) return false;  // a split product is characterized by its edges, not its own args
  if (es->rets.n != e->rets.n) return false;
  int matched = 0;
  for (MPosition *p : e->match->fun->positional_arg_positions) {
    AVar *es_arg = es->args.get(p), *e_arg = e->args.get(p);
    if (!e_arg || !es_arg) return false;
    AType *eview = cs_granular ? e_arg->out : e_arg->out->type;
    AType *sview = cs_granular ? es_arg->out : es_arg->out->type;
    AType *etype = type_intersection(eview, e->match->formal_filters.get(p));
    if (!etype->n || !sview->n) return false;
    if (etype != sview) return false;
    matched++;
  }
  return matched > 0;
}


// 0: compatible. 1: a constant differs at an ANNOTATED formal (a
// preference, see entry_set_compatibility). 2: it differs at a formal a
// DEMAND asked to keep apart (ifa/151) -- hard, or the next pass's
// re-binding would merge exactly what the demand separated.
static int edge_constant_incompatibility(AEdge *e, EntrySet *es) {
  int r = 0;
  for (MPosition *p : e->match->fun->positional_arg_positions) {
    AVar *av = es->args.get(p);
    AVar *ea = e->args.get(p);
    if (!av || !ea) continue;
    bool annotated = av->var->sym->clone_for_constants;
    if (!annotated && !es_wants_constants(es, p)) {
      // ifa/223: a site demand separates the demanded site's edges from the
      // rest (hard), and those edges from each other by constant.
      if (!es_site_wants_constants(es, p, nullptr)) continue;
      bool demanded = e->pnode && es_site_wants_constants(es, p, e->pnode);
      for (AEdge *ee : es->edges)
        if (ee && ee != e && (ee->pnode && es_site_wants_constants(es, p, ee->pnode)) != demanded) return 2;
      if (!demanded) continue;
    }
    AType css;
    av->out->set_disjunction(*ea->out, css);
    bool differs = false;
    for (CreationSet *cs : css) if (cs) if (cs->sym->constant) { differs = true; break; }
    if (!differs) continue;
    if (!annotated) return 2;
    r = 1;
  }
  return r;
}


// Build `es`'s lexical display from the first edge that reaches it.
//
// The display exists for ONE consumer: make_AVar's resolution of a Var
// belonging to an enclosing scope (`es->display[nesting_depth - 1]`),
// i.e. genuine nested functions. It is deliberately NOT part of contour
// identity any more: the consistency assert that used to live here
// enforced "one lexical display per contour", which is what made
// `edge_nest_compatible_with_entry_set` reject an otherwise-perfect
// routing candidate and forced check_split's lineage branch to mint a
// fresh contour per recursion level (073's "sole unbounded EntrySet
// generator"; measured on yopyra at 34-68 new contours per pass,
// forever -- see ifa/issues/074). pyc gives every method a
// nesting_depth it does not need, so that identity constraint was
// mostly enforcing a *phantom* display (issue 064).
//
// A contour therefore keeps whatever display its first edge stamped,
// and a later edge with a different lexical display now shares the
// contour. The consequence is a precision loss, not unsoundness: an
// enclosing-scope Var resolves through the first stamp, so two callers'
// captured variables union rather than staying separate.
static void update_display(AEdge *e, EntrySet *es) {
  // ifa/issues/212: a root edge (an exported function's outside caller) has
  // no sending contour. An exported function is at top level, so its one
  // enclosing scope is the top's contour (make_export_edge checks the depth).
  EntrySet *from = e->from ? e->from : fa->top_edge->to;
  for (int i = es->display.n; i < es->fun->sym->nesting_depth; i++)
    if (i < from->display.n)
      es->display.add(from->display[i]);
    else
      es->display.add(from);
}



static void set_entry_set(AEdge *e, EntrySet *es = 0) {
  EntrySet *new_es = es;
  if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) {
    if (es) ++fa->dbg_stage_reuse[cur_split_stage]; else ++fa->dbg_stage_mint[cur_split_stage];
  }
  if (!es) {
    new_es = new EntrySet(e->match->fun);
    e->match->fun->ess.add(new_es);
  }
  if (e->to && e->to != new_es) fa_pass_retargeted.set_add(e->to);  // ifa/111 M1: old target
  if (new_es) fa_pass_retargeted.set_add(new_es);                   // ifa/111 M1: new target
  dbg_bind(e, new_es, es == nullptr);
  e->to = new_es;
  new_es->edges.put(e);
  if (new_es->fun->sym->nesting_depth) update_display(e, new_es);
  for (MPosition *p : e->match->fun->positional_arg_positions) {
    Var *v = e->match->fun->args.get(p);
    AVar *av = make_AVar(v, new_es);
    new_es->args.put(p, av);
  }
  fill_rets(new_es, e->pnode->lvals.n);
}

static AEdge *new_AEdge(Fun *f, PNode *p, EntrySet *from) {
  AEdge *e = new AEdge;
  e->pnode = p;
  e->from = from;
  e->fun = f;
  return e;
}

static AEdge *new_AEdge(Match *m, PNode *p, EntrySet *from) {
  AEdge *e = new AEdge;
  e->pnode = p;
  e->from = from;
  e->fun = m->fun;
  e->match = m;
  return e;
}

static AEdge *copy_AEdge(AEdge *ee, EntrySet *to) {
  AEdge *e = new_AEdge(ee->match, ee->pnode, ee->from);
  e->closure = ee->closure;
  set_entry_set(e, to);
  if (!e->args.n) e->args.copy(ee->args);
  if (!e->rets.n) e->rets.copy(ee->rets);
  Vec<AEdge *> *ve = ee->from->out_edge_map.get(ee->pnode);
  if (!ve) ee->from->out_edge_map.put(ee->pnode, (ve = new Vec<AEdge *>));
  ve->set_add(e);
  return e;
}

static bool check_edge(AEdge *e, EntrySet *es) {
  form_MPositionAVar(x, e->args) {
    if (!x->key->is_positional()) continue;
    AType *filter = e->match->formal_filters.get(x->key);
    AType *es_filter = es->filters.get(x->key);
    if (filter) {
      if (es_filter) filter = type_intersection(filter, es_filter);
    } else
      filter = es_filter;
    if (filter && type_intersection(x->value->out, filter) == fa->type_world.bottom_type) return false;
  }
  return true;
}

static int entry_set_compatibility(AEdge *e, EntrySet *es) {
  int val = INT_MAX;
  if (e->match->fun->split_unique) return 0;
  // ifa/issues/075: `es->filters` (the restriction
  // find_or_make_filtered_entry_set applies -- e.g. CSM's "only this
  // CreationSet") was otherwise invisible here: a candidate whose
  // filters have ZERO type-overlap with the edge's actual arguments
  // could still be selected, purely on accumulated-type score.
  // find_best_entry_sets (the caller) is the general-purpose fallback
  // for "where does an edge with unresolved ->to go" -- reachable any
  // time a route gets nulled (redispatch, apply_entry_set_split, CSM's
  // own machinery) -- and had none of check_edge's filter awareness
  // that check_split's recursive-knot reuse already applies a few
  // lines below. Genuine correctness fix, verified zero-regression
  // (PYC_CSM on or off) -- but NOT sufficient on its own to stop a
  // filtered product from being outscored by the wider, unfiltered
  // original it was split FROM: this only rejects a ZERO-overlap
  // candidate, and a still-union-typed edge has non-empty overlap with
  // EITHER a CS-partitioned sibling OR the unfiltered original (which
  // has no filter to conflict with at all), so this gate never fires
  // for that case and the SCORING (unchanged) still picks the
  // original's exact type match over a sibling's partial one. Traced
  // and confirmed on sha.py: this fix does not change its outcome
  // (still fails to converge) -- see the issue doc's "Filter-aware
  // attempt" update for the full trace and why a further scoring
  // tweak was considered and rejected as likely to relocate rather
  // than fix that specific case.
  if (!check_edge(e, es)) return 0;
  switch (edge_type_compatible_with_entry_set(e, es)) {
    case 1:
      break;
    case 0:
#if 0
      // eager splitting doesn't help
      if (analysis_pass == 0 && !initial_compatibility(e, es))
        return 0;
#endif
      val -= 4;
      break;
    case -1:
      return 0;
  }
  if (es_wants_any_constants(es)) {
    int ci = edge_constant_incompatibility(e, es);
    if (ci == 2) return 0;
    if (ci) {
      // ifa/issues/045: for clone_methods_per_cs classes' functions
      // (ctor wrappers with clone_for_constants formals), differing
      // constants are a HARD incompatibility, not a preference --
      // the soft `val -= 1` still matches the merged ES when no
      // better candidate exists, so `range(0, 0)` and `range(0, 2)`
      // merged their j constants (-> constant cap -> generic int64)
      // and no violation ever forced the split (issue 040's chain,
      // link 2 in its final form). Scoped to the new opt-in flag:
      // making this hard for ALL clone_for_constants functions
      // (list.__getitem__ keys etc.) would eagerly fan out contours
      // that today only split on violation evidence.
      if (e->match->fun->sym && e->match->fun->sym->clone_methods_per_cs) return 0;
      val -= 1;
    }
  }
  return val;
}

static AEdge *set_or_copy_AEdge(AEdge *e, EntrySet *es, Vec<AEdge *> &ees) {
  if (!ees.n) {
    set_entry_set(e, es);
    ees.add(e);
    return e;
  } else {
    AEdge *new_e = copy_AEdge(e, es);
    ees.add(new_e);
    return new_e;
  }
}

// ifa/issues/075: when an edge's actual argument type at some position
// is itself a union spanning >=2 EntrySets that are each filtered
// (find_or_make_filtered_entry_set) to a DIFFERENT, non-overlapping
// CreationSet-based AType at that position -- genuine CS-partition
// siblings, e.g. CSM's element-CS split products -- binding the edge
// to a SINGLE "best" target (find_best_entry_sets' only mode, below)
// necessarily widens THAT target's accumulated type to include the
// whole union, undoing the partition; the sibling that loses the
// score contest never sees this edge at all. Confirmed on sha.py this
// is what silently undoes CSM's split every time a caller reproduces
// the wide-typed argument (see the issue doc's "root cause" trail).
//
// Fan the edge out across every sibling it overlaps instead, mirroring
// split_edges' own redispatch+copy_AEdge shape (set_or_copy_AEdge,
// just above, already implements "first bind, rest copy" -- unused
// for more than one target until now). Only fires when the candidate
// siblings' filters JOINTLY COVER the edge's whole effective type at
// that position: a partial match (some CS in the union has no
// matching filtered sibling) falls through to the single-best logic
// unchanged, since fanning across an incomplete partition would drop
// the uncovered remainder's representation entirely -- worse than not
// fanning. entry_set_compatibility (already filter-aware) is reused
// per candidate, so nest/type/sset/constant compatibility are all
// still enforced exactly as the single-best path enforces them.
static bool find_fanout_entry_sets(AEdge *e, Vec<AEdge *> &edges) {
  form_MPositionAVar(pa, e->args) {
    if (!pa->key->is_positional()) continue;
    AVar *a = pa->value;
    if (!a || !a->out) continue;
    MPosition *p = pa->key;
    AType *filter = e->match->formal_filters.get(p);
    AType *eff = filter ? type_intersection(a->out, filter) : a->out;
    if (eff->sorted.n < 2) continue;
    Vec<EntrySet *> cands;
    AType *covered = fa->type_world.bottom_type;
    for (EntrySet *x : e->match->fun->ess) {
      AType *es_filter = x->filters.get(p);
      if (!es_filter) continue;  // only genuine CS-partition siblings
      AType *ov = type_intersection(eff, es_filter);
      if (ov == fa->type_world.bottom_type) continue;
      if (entry_set_compatibility(e, x) <= 0) continue;
      cands.add(x);
      covered = type_union(covered, ov);
    }
    if (cands.n < 2 || covered != eff) continue;
    qsort_by_id(cands);
    for (int i = 0; i < cands.n; i++) set_or_copy_AEdge(e, cands[i], edges);
    return true;
  }
  return false;
}

static int find_best_entry_sets(AEdge *e, Vec<AEdge *> &edges) {
  if (find_fanout_entry_sets(e, edges)) return 1;
  EntrySet *es = nullptr;
  int val = -1;
  for (EntrySet *x : e->match->fun->ess) {
    int v = entry_set_compatibility(e, x);
    if (v > 0 && v > val) {
      es = x;
      if (v == INT_MAX) break;
      val = v;
    }
  }
  if (es) {
    set_or_copy_AEdge(e, es, edges);
    return 1;
  }
  return 0;
}

// `avoid` (when non-null) is the EntrySet a type-driven split is
// detaching `e` AWAY from: pending-backedge and parent-split routes
// that would bind the edge straight back into it are skipped. The
// pending map's monomorphic-recursion binding ("recursion follows
// its split-off caller contour" -- record_backedges) is a default,
// not evidence; when the splitter has concrete type evidence that a
// recursive edge does NOT belong with its enclosing contour, the
// default must yield or the split silently no-ops and the same
// decision re-derives every pass (observed: 2-level polymorphic
// recursion -- f([[1,2],[3,4]]) -- stalled with the level-1 contour
// permanently holding {list, int64}).
static int check_split(AEdge *e, Vec<AEdge *> &ees, EntrySet *avoid = nullptr) {
  if (!e->from) return 0;
  if (Vec<EntrySet *> *ess = e->from->pending_es_backedge_map.get(e)) {
    // Issue 035: hash-set Vec — copy_AEdge creation order (edge
    // ids, schedule) must not follow heap layout.
    Vec<EntrySet *> sorted_ess;
    for (EntrySet *es : *ess) if (es && es != avoid) {
      // ifa/225: a split detaching `e` has converged types to judge the route
      // by. Two recorded routes otherwise hand the edge to each other for
      // ever: `avoid` vetoes only the one being left, and the split never
      // takes effect.
      if (avoid && edge_type_compatible_with_entry_set(e, es) != 1) continue;
      sorted_ess.add(es);
    }
    qsort_by_id(sorted_ess);
    // Bind the edge to ONE recorded ES (the canonical first), not a
    // COPY per recorded ES: argument types haven't flowed at bind
    // time, so a fan-out can't be filtered here, and a residual
    // multi-ES fan on a DIRECT call (constant callee) survives to
    // codegen as an unresolvable dispatch -- write_send emitted
    // `if (fn == &clone1) ... else if (fn == &clone2)` over the
    // callee's own address, always taking branch 1 and calling the
    // wrong contour with the other level's receivers (garbage
    // field reads in issues/029's recursive deepcopy trees). If
    // the single binding is type-wrong, the next pass's splitter
    // re-derives the level split from real evidence -- the same
    // level-by-level convergence the recursive-ES machinery
    // already relies on.
    if (sorted_ess.n) {
      set_or_copy_AEdge(e, sorted_ess[0], ees);
      return 1;
    }
    // Every route was the avoided ES: fall through to the
    // split/fresh-ES paths below.
  }
  if (e->from->split) {
    Vec<AEdge *> *m = e->from->split->out_edge_map.get(e->pnode);
    if (m) {
      // Issue 035: same — first-match routing over a hash-set Vec.
      Vec<AEdge *> sorted_m;
      for (AEdge *ee : *m) if (ee) sorted_m.add(ee);
      qsort_by_id(sorted_m);
      for (AEdge *ee : sorted_m) if (ee) {
        // A candidate is only a routing target if it currently HAS a
        // target. `out_edge_map` is not a set of live, bound edges: it
        // also holds edges get_AEdges minted but dispatch never bound,
        // and — the case that bites here — the edges of a group
        // apply_entry_set_split has just detached (`x->to = 0` for the
        // whole group, then re-bind one at a time), which are visible
        // in this map for the duration of that second loop. Both
        // deref null below (`ee->to->filters` inside check_edge,
        // `ee->match->fun`). Latent since the split-lineage path was
        // written; exposed by ifa/issues/098's reset fix shifting
        // dijkstra's contour trajectory onto it.
        if (!ee->to || !ee->match) continue;
        if (ee->to == avoid) continue;
        if (!check_edge(e, ee->to)) continue;
        if (ee->match->fun == e->match->fun) {
          if (e->match->fun->split_unique) {
            // Issue 073: this split-lineage mint is the sole unbounded
            // EntrySet generator (measured: ~all divergence-time mints on
            // adatron/057/plcfrs came from here). It fires once per
            // recursive invocation because the candidate `ee->to` carries
            // the split-PARENT's display while `e->from` is the CHILD, so
            // `edge_nest_compatible` fails by construction every level, and
            // each mint links a new `->split` — an unbounded call-context
            // chain that bypasses the ordinary `(type x data)` dedup.
            //
            // On the normal (flow-time) call path, tie the recursive knot
            // by *exact type identity* instead: if an existing contour of
            // this fun is a HARD type match (edge_type_compatible == 1) and
            // nest-compatible (so update_display won't assert and no
            // type-different contours merge — a soft find_best_entry_sets
            // reuse would, regressing match_seq), reuse it; recursion of
            // same-depth methods shares one display, so once its arg types
            // stabilize (finite type domain) such a sibling exists and the
            // knot ties. A genuinely new monomorphic arg-type tuple finds no
            // hard match and still mints its own contour. `split_unique`
            // keeps its forced-fresh contract; a split-detach (`avoid`)
            // keeps the lineage mint (find_best is skipped there anyway).
            if (!avoid && !e->match->fun->split_unique) {
              EntrySet *knot = nullptr;
              for (EntrySet *x : e->match->fun->ess)
                if (x && edge_type_compatible_with_entry_set(e, x) == 1)
                  if (!knot || x->id < knot->id) knot = x;  // deterministic (issue 035)
              if (knot) {
                set_or_copy_AEdge(e, knot, ees);
                return 1;
              }
            }
            set_entry_set(e);
            e->to->split = ee->to;
            ees.add(e);
            return 1;
          } else
            set_or_copy_AEdge(e, ee->to, ees);
        }
      }
      if (ees.n) return 1;
    }
  }
  return 0;
}

// ifa/issues/101: what DISCRIMINATOR the split currently being applied
// used. Hard reuse matches candidate contours on argument types, so it is
// only sound evidence when types are what the split separated on -- a
// setter- or mark-driven split can produce two contours with identical
// argument types on purpose, and reusing across them undoes it. Set
// around the split route's make_entry_set call; 0 outside.
static int cur_split_type_only = 0;



static bool es_preserves_filters(EntrySet *from, EntrySet *to) {
  if (!from || !to) return false;
  form_MPositionAType(x, from->filters) {
    if (!x->key || !x->value) continue;
    AType *tf = to->filters.get(x->key);
    if (!tf || type_diff(tf, x->value) != fa->type_world.bottom_type) return false;
  }
  return true;
}

// pyc issues/225: formals a computed-name demand (issues/219) has asked to
// partition BY CLASS. `"visit_" + node.__class__.__name__` needs one name per
// contour, so the parts are the classes `node` holds, None included (it has a
// name of its own). Recorded as a DECISION, like the split ledger: once the
// demand has been observed, every edge into the function is routed to its
// class's contour as it is bound, not only the edges of the contour where the
// demand was seen. Without that, each new caller contour (a `generic_visit`
// per class) brought the whole node union to a fresh contour, which the next
// wave split again; the stall guard stopped it first. The demand alone
// decides WHETHER; the class only names WHICH part.
static Map<Fun *, Vec<MPosition *> *> class_partition_demand;
// The functions the analysis has reached so far (the stall guard's baseline).
static Vec<Fun *> stall_reached_funs;

static bool class_partition_at(Fun *f, MPosition *p) {
  Vec<MPosition *> *ps = class_partition_demand.get(f);
  return ps && ps->in(p);
}

static void record_class_partition(AVar *formal) {
  if (!formal->contour_is_entry_set) return;
  EntrySet *es = (EntrySet *)formal->contour;
  if (!es || !es->fun) return;
  // Only a union of several classes: a formal holding several constants of
  // one class (str.__add__'s operand) has one name already.
  Sym *cls = nullptr;
  bool several = false;
  for (CreationSet *c : formal->out->type->sorted)
    if (c && c->sym) {
      if (!cls) cls = c->sym;
      else if (c->sym != cls) { several = true; break; }
    }
  if (!several) return;
  for (MPosition *p : es->fun->positional_arg_positions)
    if (es->fun->args.get(p) == formal->var) {
      Vec<MPosition *> *ps = class_partition_demand.get(es->fun);
      if (!ps) class_partition_demand.put(es->fun, (ps = new Vec<MPosition *>));
      if (!ps->in(p)) {
        ps->add(p);
        if (getenv("IFA_DBG_CLASSPART"))
          fprintf(stderr, "[classpart] p=%d fun=%s#%d formal=%s: partition by class\n", analysis_pass,
                  es->fun->sym->name ? es->fun->sym->name : "?", es->fun->sym->id,
                  formal->var->sym->name ? formal->var->sym->name : "?");
      }
      return;
    }
}

// The contour of `f` for class `c->sym` at `p`: one whose filter at `p` holds
// only that class. Other positions must agree too: with `base` (a split's own
// filters) exactly, with an edge `e` by having its types in reach. A contour
// already admitting `c` wins; otherwise the class's contour is widened to it,
// so a class gains a CreationSet without gaining a contour; only a class seen
// for the first time makes one.
static EntrySet *class_home(Fun *f, MPosition *p, CreationSet *c, AEdge *e, Map<MPosition *, AType *> *base,
                            EntrySet *lineage) {
  EntrySet *containing = nullptr, *same_class = nullptr;
  for (EntrySet *x : f->ess) if (x) {
    AType *pf = x->filters.get(p);
    if (!pf || !pf->sorted.n) continue;
    bool one_class = true;
    for (CreationSet *o : pf->sorted) if (!o || o->sym != c->sym) { one_class = false; break; }
    if (!one_class) continue;
    bool agree = true;
    form_MPositionAType(k, x->filters) {
      if (!agree || !k->key || k->key == p) continue;
      if (base) {
        if (base->get(k->key) != k->value) agree = false;
      } else if (e) {
        AVar *a = e->args.get(k->key);
        if (a && a->out && type_intersection(a->out, k->value) == fa->type_world.bottom_type) agree = false;
      }
    }
    if (agree && base) {
      form_MPositionAType(k, *base) if (k->key && k->key != p && x->filters.get(k->key) != k->value) agree = false;
    }
    if (!agree) continue;
    if (pf->set_in(c)) {
      if (!containing || x->id < containing->id) containing = x;
    } else if (!same_class || x->id < same_class->id)
      same_class = x;
  }
  if (containing) return containing;
  if (same_class) {
    same_class->filters.put(p, type_union(same_class->filters.get(p), make_AType(c)));
    return same_class;
  }
  EntrySet *res = new EntrySet(f);
  f->ess.add(res);
  if (getenv("IFA_DBG_CLASSPART"))
    fprintf(stderr, "[classhome] p=%d fun=%s new es%d for %s (base=%d edge=%d)\n", analysis_pass,
            f->sym->name ? f->sym->name : "?", res->id, c->sym->name ? c->sym->name : "?", base ? 1 : 0, e ? e->id : -1);
  if (base) form_MPositionAType(k, *base) if (k->key && k->key != p) res->filters.put(k->key, k->value);
  res->filters.put(p, make_AType(c));
  res->split = lineage;
  if (lineage && !res->split_origin) res->split_origin = lineage;
  return res;
}

// Bind `e` to its classes' contours, when its function carries a class
// partition and the edge's argument there has types yet.
//
// `split` is the contour a stage is splitting this edge out of (by some
// other position). An edge bringing one class there is left to the split:
// its products copy `split`'s filters, the class filter included, so the
// edge keeps its class while the split takes effect. Routing it here
// instead returned it to its class's contour -- usually `split` itself --
// and the split never landed: stage 0 retried every pass and the edges
// multiplied to the pass limit (logging's callHandlers, split by `record`).
// Only an edge bringing several classes still needs the fan-out.
static bool route_by_class(AEdge *e, Vec<AEdge *> &edges, EntrySet *split = nullptr) {
  Vec<MPosition *> *ps = class_partition_demand.get(e->match->fun);
  if (!ps) return false;
  for (MPosition *p : *ps) {
    AVar *a = e->args.get(p);
    if (!a || !a->out) continue;
    AType *t = a->out->type;
    if (AType *ff = e->match->formal_filters.get(p)) t = type_intersection(t, ff);
    if (!t->sorted.n) continue;
    if (split) {
      // The edge stands for the part of its argument `split` accepts, not for
      // the whole union: a call on {Num, Neg, Add} has one edge per class, and
      // the one in Neg's contour, taken out of it, went to Num's (issues/275).
      if (AType *sf = split->filters.get(p)) t = type_intersection(t, sf);
      if (!t->sorted.n) continue;
      Sym *only = nullptr;
      bool several = false;
      for (CreationSet *c : t->sorted)
        if (c && c->sym) {
          if (!only) only = c->sym;
          else if (c->sym != only) { several = true; break; }
        }
      if (!several) continue;
    }
    Vec<EntrySet *> targets;
    for (CreationSet *c : t->sorted)
      if (c && c->sym) {
        EntrySet *tes = class_home(e->match->fun, p, c, e, nullptr, nullptr);
        if (!targets.in(tes)) targets.add(tes);
      }
    if (!targets.n) continue;
    qsort_by_id(targets);
    // A sibling edge at this call already bound to a class's contour is
    // that class's route: reuse it. Copying again each time a split
    // detaches and rebinds these edges multiplies them every pass.
    Vec<AEdge *> *m = e->from->out_edge_map.get(e->pnode);
    for (EntrySet *tes : targets) {
      AEdge *have = nullptr;
      if (m)
        for (AEdge *g : *m)
          if (g && g != e && g->to == tes && g->match == e->match) { have = g; break; }
      if (have) {
        if (!edges.in(have)) edges.add(have);
        continue;
      }
      set_or_copy_AEdge(e, tes, edges);
    }
    // Every class already had its edge: `e` is a duplicate of them; bind it
    // to the first so it is not left unbound.
    if (!e->to) {
      set_entry_set(e, targets[0]);
      edges.add(e);
    }
    return true;
  }
  return false;
}

// pyc issues/225: asked at quiescence, beside reroute_uncovered_edges. A call
// into a class-partitioned function was routed by the classes its argument
// held when it was bound; a class that arrived since reaches no contour (its
// edges' filters drop it, and None, which no dispatch rejects, is dropped
// silently). Give each such CreationSet its class's contour, as binding would.
typedef MapElem<Fun *, Vec<MPosition *> *> MapElemFunPositions;

// One call, one class, one contour. Every edge of a call has the call's own
// arguments, so nothing but the class sets two of them apart, and at run time
// nothing else can choose: a second contour for a class (made by a split that
// took only some of the call's edges, or for a CreationSet of the class that
// came later) left the call undispatchable (issues/275). Its edges join the
// first, whose filter takes what theirs did.
static int join_class_contours() {
  int n = 0;
  form_Map(MapElemFunPositions, x, class_partition_demand) {
    Fun *callee = x->key;
    if (!callee) continue;
    Vec<AEdge *> in;
    for (EntrySet *es : callee->ess) if (es)
      for (AEdge *e : es->edges) if (e && e->to == es && e->from && e->pnode && e->match) in.add(e);
    qsort_by_id(in);
    for (MPosition *p : *x->value)
      for (AEdge *e : in) {
        AType *ef = e->to->filters.get(p);
        if (!ef || !ef->sorted.n) continue;
        Sym *cls = ef->sorted[0]->sym;
        auto only = [&](AType *f) {
          if (!f || !f->sorted.n) return false;
          for (CreationSet *c : f->sorted) if (c->sym != cls) return false;
          return true;
        };
        if (!only(ef)) continue;
        Vec<AEdge *> *m = e->from->out_edge_map.get(e->pnode);
        if (!m || !e->from->out_edges.set_in(e)) continue;
        EntrySet *first = e->to;
        for (AEdge *g : *m)
          if (g && g->to && g->to->fun == callee && g->match == e->match && e->from->out_edges.set_in(g) &&
              g->to->id < first->id && only(g->to->filters.get(p)))
            first = g->to;
        if (first == e->to) continue;
        first->filters.put(p, type_union(first->filters.get(p), ef));
        e->to->edges.del(e);
        e->to = 0;
        e->filtered_args.clear();
        set_entry_set(e, first);
        ++n;
      }
  }
  return n;
}

static int route_new_classes() {
  int n = 0;
  form_Map(MapElemFunPositions, x, class_partition_demand) {
    Fun *callee = x->key;
    if (!callee) continue;
    for (MPosition *p : *x->value) {
      Vec<EntrySet *> ess;
      ess.copy(callee->ess);
      for (EntrySet *es : ess) if (es) {
        Vec<AEdge *> in;
        for (AEdge *e : es->edges) if (e && e->from && e->pnode && e->match) in.add(e);
        for (AEdge *e : in) {
          AVar *a = e->args.get(p);
          if (!a || !a->out) continue;
          AType *t = a->out->type;
          if (AType *ff = e->match->formal_filters.get(p)) t = type_intersection(t, ff);
          Vec<AEdge *> *m = e->from->out_edge_map.get(e->pnode);
          if (!m) continue;
          // An edge bound before the partition was recorded sits on a
          // contour holding several classes at `p`: that contour is the
          // merge the partition exists to undo, so the edge moves to its
          // classes' contours as binding would now put it.
          auto single_class = [&](AType *gf) {
            if (!gf || !gf->sorted.n) return false;
            for (CreationSet *o : gf->sorted) if (!o || o->sym != gf->sorted[0]->sym) return false;
            return true;
          };
          // Or its contour already holds one class there, whatever that
          // contour's filter says (a stage-0 product filters on another
          // position): moving the edge back to the class contour would undo
          // that split every pass. A contour whose formal holds several
          // classes is the merge, and its edges move.
          auto one_class_type = [](AType *x) {
            Sym *only = nullptr;
            if (!x) return false;
            for (CreationSet *c : x->sorted)
              if (c && c->sym) {
                if (!only) only = c->sym;
                else if (c->sym != only) return false;
              }
            return only != nullptr;
          };
          if (!e->to) continue;  // detached by reroute_uncovered_edges; it rebinds at dispatch
          AVar *cf = e->to->args.get(p);
          bool held_one = cf && cf->out && one_class_type(cf->out) && one_class_type(t);
          if (held_one) continue;
          bool moved = single_class(e->to->filters.get(p));
          for (CreationSet *c : t->sorted) {
            // Instances and None only: a scalar beside them is an
            // irrepresentable union, a violation for the splitters.
            if (!c || !c->sym || (c->sym != sym_nil_type && (c->sym->type_kind != Type_RECORD || c->sym->num_kind)))
              continue;
            bool covered = false;
            for (AEdge *g : *m)
              if (g && g->to && g->fun == callee) {
                AType *gf = g->to->filters.get(p);
                if (single_class(gf) && gf->set_in(c)) { covered = true; break; }
              }
            if (covered) continue;
            EntrySet *home = class_home(callee, p, c, e, nullptr, nullptr);
            if (!moved) {
              set_entry_set(e, home);
              moved = true;
            } else
              copy_AEdge(e, home);
            ++n;
          }
        }
      }
    }
  }
  return n;
}

// Every type `e` brings at a filtered position of `es` passes that filter.
static bool edge_fits_filters(AEdge *e, EntrySet *es) {
  if (!es->filters.n) return false;
  form_MPositionAType(x, es->filters) {
    if (!x->key || !x->value) continue;
    AVar *a = e->args.get(x->key);
    if (!a || !a->out) return false;
    AType *t = a->out->type;
    if (AType *ff = e->match->formal_filters.get(x->key)) t = type_intersection(t, ff);
    if (type_diff(t, x->value) != fa->type_world.bottom_type) return false;
  }
  return true;
}

static void make_entry_set(AEdge *e, Vec<AEdge *> &edges, EntrySet *split = nullptr, EntrySet *preference = 0) {
  if (e->to) {
    edges.add(e);
    return;
  }
  if (route_by_class(e, edges, split)) return;
  // pyc issues/225: an edge a split is rebinding joins a sibling at its own
  // call (same caller contour, node and match) whose contour already has
  // exactly its types. Copies a class fan-out made become such duplicates
  // once the argument narrows to one class; minting each its own product
  // gave one call several identical contours, which no dispatch can tell
  // apart (enum_init_methods: four `append` contours for one site).
  if (split) {
    Vec<AEdge *> *m = e->from ? e->from->out_edge_map.get(e->pnode) : nullptr;
    EntrySet *same = nullptr;
    if (m)
      for (AEdge *g : *m)
        if (g && g != e && g->match == e->match && g->to && g->to != split && edge_fits_filters(e, g->to) &&
            (!same || g->to->id < same->id))
          same = g->to;
    if (same) {
      set_or_copy_AEdge(e, same, edges);
      return;
    }
  }
  // `split` is the ES this edge is being detached from (apply_entry_
  // set_split); routes that would re-bind straight back into it are
  // vetoed -- see check_split's `avoid` comment.
  if (check_split(e, edges, split)) return;
  EntrySet *es = nullptr;
  if (!split) {
    if (find_best_entry_sets(e, edges)) return;
  } else if (hard_reuse_enabled()) {
    EntrySet *hard = nullptr;
    // Mode 5: mode 4, but only when the split's own discriminator was
    // argument types. See cur_split_type_only.
    if (hard_reuse_enabled() >= 4 && !(hard_reuse_enabled() >= 5 && !cur_split_type_only)) {
      // Route by the contour's durable type key: find the contour whose
      // recorded (converged, previous-pass) formal types EQUAL this
      // edge's filtered actuals. A lookup, not a score -- so the answer
      // does not depend on when in the pass it is asked, and there is no
      // symmetric "anything but `split`" choice to ping-pong between.
      for (EntrySet *x : e->match->fun->ess) {
        if (!x || x == split || x->type_key_pass < 0 || !x->args.n) continue;
        if (!es_preserves_filters(split, x)) continue;
        bool all = true;
        int matched = 0;
        for (MPosition *p : e->match->fun->positional_arg_positions) {
          AVar *e_arg = e->args.get(p);
          if (!e_arg) continue;
          AType *k = x->type_key.get(p);
          AType *etype = type_intersection(e_arg->out->type, e->match->formal_filters.get(p));
          if (!k || !etype->n || k != etype) { all = false; break; }
          matched++;
        }
        if (all && matched && (!hard || x->id < hard->id)) hard = x;
      }
      if (hard) {
        if (getenv("IFA_DBG_HARDREUSE"))
          fprintf(stderr, "HARDREUSE4 p=%d fun=%s#%d e=%d split=es%d -> es%d (fun has %d ess)\n", analysis_pass,
                  e->match->fun->sym && e->match->fun->sym->name ? e->match->fun->sym->name : "?",
                  e->match->fun->sym ? e->match->fun->sym->id : -1, e->id, split ? split->id : -1, hard->id,
                  e->match->fun->ess.n);
        set_or_copy_AEdge(e, hard, edges);
        return;
      }
      hard = nullptr;
    }
    for (EntrySet *x : e->match->fun->ess)
      // `fun->ess` on this route also holds BARE products (filters +
      // split lineage only; set_entry_set is what populates args/rets),
      // which entry_set_compatibility asserts on
      // (`edge_type_compatible_with_entry_set`'s `assert(e->args.n &&
      // es->args.n)` -- kanoodle aborts without this). The flow-time
      // caller never sees them, so the assert has always held there.
      if (hard_reuse_enabled() < 4 && x && x != split && x->args.n && e->args.n &&
          entry_set_compatibility(e, x) == INT_MAX &&
          (hard_reuse_enabled() < 2 ||
           edge_type_identical_to_entry_set(e, x, hard_reuse_enabled() >= 3)))
        if (!hard || x->id < hard->id) hard = x;  // deterministic (issue 035)
    if (hard) {
      if (getenv("IFA_DBG_HARDREUSE"))
        fprintf(stderr, "HARDREUSE p=%d fun=%s#%d e=%d from=es%d split=es%d -> es%d (fun has %d ess)\n",
                analysis_pass, e->match->fun->sym && e->match->fun->sym->name ? e->match->fun->sym->name : "?",
                e->match->fun->sym ? e->match->fun->sym->id : -1, e->id, e->from ? e->from->id : -1,
                split ? split->id : -1, hard->id, e->match->fun->ess.n);
      set_or_copy_AEdge(e, hard, edges);
      return;
    }
  }
  if (!es) es = preference;
  set_entry_set(e, es);
  if (!es) {
    e->to->split = split;
    if (split && split->filters.n) e->to->filters.copy(split->filters);
    // ifa/133: the same parent, recorded durably. `split` is cleared every
    // pass; `split_origin` is not.
    if (!e->to->split_origin) e->to->split_origin = split;
    // ifa/issues/075: this is the "leftover group" mint -- an edge
    // being detached FROM `split` that neither the ledger nor a
    // preference could route, so a fresh ES is minted for it (and
    // whatever other leftovers this same detach's later edges share
    // `e->to` as their own `preference`, above). Without this, the
    // fresh ES defaults to EntrySet's ctor: no filters at all, even
    // though every edge landing here is, by construction, still an
    // edge of `split` -- so if `split` itself was filtered (e.g. one
    // of CSM's element-CS products), this silently DISCARDS that
    // restriction, recreating an unfiltered catch-all that reabsorbs
    // whatever union `split`'s own filter was keeping apart. Confirmed
    // as the actual seed of sha.py's non-termination: traced split
    // with filters.n==1 minting a leftover ES with filters.n==0,
    // which CSM then finds "divergent" and re-splits every pass,
    // forever (see the issue doc's "structural leak" update for the
    // full trace). Copying split's filters here is the direct fix --
    // this leftover home is still a subset of split's own scope, so
    // inheriting its restriction is always correct, never a widening.
    if (split) e->to->filters.copy(split->filters);
  }
  edges.add(e);
}

void flow_var_type_permit(AVar *v, AType *t) {
  if (!v->restrict)
    v->restrict = t;
  else
    v->restrict = type_union(t, v->restrict);
  AType *tt = type_intersection(v->in, v->restrict);
  if (v->restrict_pred != RP_None) tt = apply_restrict_pred(v, tt);
  if (v->num_coerce) tt = type_coerce_numeric_constants(tt, v->num_coerce);
  if (tt != v->out) {
    assert(tt != fa->type_world.top_type);
    v->out = tt;
    propagate_out_change(v);
  }
}

void flow_var_permit_pred(AVar *v, AVarRestrictPred pred, Sym *cls, AType *classes) {
  if (pred == RP_None) return;
  if (v->restrict_pred == RP_None) {
    v->restrict_pred = pred;
    v->restrict_pred_cls = cls;
    v->restrict_pred_classes = classes;
  } else if (v->restrict_pred != pred || v->restrict_pred_cls != cls || v->restrict_pred_classes != classes) {
    return;  // composition not implemented; bail (survey S1 notes
             // the precision loss for chained predicates)
  }
  AType *tt = v->in;
  if (v->restrict) tt = type_intersection(tt, v->restrict);
  tt = apply_restrict_pred(v, tt);
  if (v->num_coerce) tt = type_coerce_numeric_constants(tt, v->num_coerce);
  if (tt != v->out) {
    assert(tt != fa->type_world.top_type);
    v->out = tt;
    propagate_out_change(v);
  }
}

// static inline void flow_var_type_permit(AVar *v, Sym *s) { flow_var_type_permit(v, make_abstract_type(s)); }

void add_var_constraint(AVar *av, Sym *s) {
  if (!s) s = av->var->sym;
  assert(s->type_kind != Type_VARIABLE);
  s = unalias_type(s);
  if (s->type && !s->is_pattern) {
    if (s->is_external && (s->type->num_kind || s->type == sym_string || s->type->is_system_type))
      update_gen(av, s->type->abstract_type);
    if (s->is_constant)  // for constants, the abstract type is the concrete
                         // type
      update_gen(av, make_abstract_type(s));
    if (s->is_symbol || s->is_fun) update_gen(av, make_abstract_type(s));
    if (s->type_kind != Type_NONE) update_gen(av, make_class_value_type(s->meta_type));
  }
}

AVar *get_element_avar(CreationSet *cs) {
  if (!cs->sym->element) return 0;
  AVar *elem = unique_AVar(cs->sym->element->var, cs);
  cs->added_element_var = 1;
  return elem;
}

void set_container(AVar *av, AVar *container) {
  assert(!av->container || av->container == container);
  av->container = container;
  if (av->lvalue) av->lvalue->container = container;
}

// FA-created internal Vars (a PNode's tvals), registered here as well as
// in their Fun's fa_all_Vars. That list is REBUILT from the CFG by
// Fun::collect_Vars, which can drop a tval created earlier, and the
// per-pass reset (foreach_var) finds Vars only through it and allsyms.
// A dropped one kept its values across passes: measured (issues/110) as
// a bound-method closure's receiver tval in __main__ still holding a
// tuple CreationSet no creation point produced any more, several passes
// later, which reached tuple.__getitem__ with no element type. Every pass
// must re-derive from bottom; this makes the reset complete for them.
Vec<Var *> fa_internal_vars;
Map<Var *, PNode *> set_index_tval_store;

void fill_tvals(Fun *fn, PNode *p, int n) {
  p->tvals.fill(n);
  for (int i = 0; i < n; i++) {
    if (!p->tvals[i]) {
      Sym *s = new_Sym();
      s->nesting_depth = fn->sym->nesting_depth + 1;
      s->in = fn->sym;
      p->tvals[i] = new Var(s);
      p->tvals[i]->is_internal = 1;
      s->var = p->tvals[i];
      fn->fa_all_Vars.add(p->tvals[i]);
      fa_internal_vars.add(p->tvals[i]);
    }
  }
}

static void make_kind(PNode *p, EntrySet *es, Sym *kind, AVar *container, Vec<Var *> *vars, Vec<AVar *> *avars,
                      int vstart, int tstart, int l) {
  CreationSet *cs = creation_point(container, kind, l);
  // ifa/132: two creation points of DIFFERENT arity reaching one
  // CreationSet means it has NO STATIC ARITY. This is exactly the rule
  // get_sym_tup already applies ACROSS an equivalence class
  // (clone.cc:1268, `if (n != cs->vars.n) tup = false`), applied WITHIN a
  // CreationSet -- where `cs->vars.n` is a single number that cannot
  // express the disagreement and silently keeps the larger arity.
  //
  // Without it, `b = [2, 3]` and `k = []` sharing a CS (PYC_CSDCPA1) give
  // that CS a 2-field RECORD layout, `len()` folds to the constant 2
  // (`return 2;` in the emitted C), and `k` prints `[0, 0]`.
  // `no_static_arity` is what makes tuple_able() false, so clone gives the
  // CS list layout and `len` becomes a runtime read -- the same remedy
  // fa.cc:2398 already applies to prim_make's dynamic-length containers.
  //
  // Tested on `static_arity` and not `vars.n`: a zero-arity creation point
  // calls `vars.fill(0)`, a no-op, so `vars.n` cannot tell an EMPTY
  // container from an UNDECIDED one. With the arity-keyed identity in
  // creation_point above, this is now the SAFETY NET -- it catches a merge
  // that arrived by some other route (the cs_map memo, split-parent
  // inheritance, the mold) and keeps it sound rather than silently wrong.
  if (cs->static_arity < 0) {
    cs->static_arity = l;
  } else if (cs->static_arity != l) {
    if (!cs->no_static_arity && getenv("IFA_DBG_ARITY"))
      fprintf(stderr, "[arity] p=%d cs=%d sym=%s had=%d now=%d -> no_static_arity\n", analysis_pass, cs->id,
              kind->name ? kind->name : "?", cs->static_arity, l);
    if (!cs->no_static_arity) dispatch_arity_epoch++;
    cs->no_static_arity = 1;
  }
  cs->vars.fill(l);
  for (int i = 0; i < l; i++) {
    AVar *av = nullptr;
    if (avars)
      av = avars->v[vstart + i];
    else
      av = make_AVar(vars->v[vstart + i], es);
    Var *tv = p->tvals[tstart + i];
    tv->sym->is_lvalue = av->var->sym->is_lvalue;
    if (!cs->vars[i]) cs->vars[i] = unique_AVar(av->var, cs);
    AVar *iv = cs->vars[i];
    AVar *atv = make_AVar(tv, es);
    set_container(atv, container);
    flow_vars(av, atv);
    flow_vars(atv, iv);
    // ifa/issues/104: deliberately NO flow into the container's generic
    // element here. `list` does not do it either, and that is exactly why
    // a heterogeneous list read only by constant indices keeps precise
    // per-field types: its element stays BOTTOM, which is what
    // tuple_able() tests for. The element is populated on USE -- dynamic
    // indexing, iteration, append -- not on construction. An earlier
    // version of PYC_TUPELEM added the flow here and broke 11 tests by
    // leaking a heterogeneous tuple's field union into its constant-index
    // reads. Monomorphicity is asked of `cs->vars`, not of the element.
    if (iv->var->sym->name) cs->var_map.put(iv->var->sym->name, iv);
    // ifa/132, the other half of the arity check above. ifa/104 leaves the
    // generic element BOTTOM on purpose, because that is what tuple_able()
    // tests and what keeps a record-able container's per-index types
    // precise. But a container whose creation points disagree on arity is
    // NOT record-able: clone gives it list layout, and list layout reads
    // through the generic element. Leaving it bottom types every element
    // `_CG_void_type` and codegen fails outright
    // ("incompatible integer to pointer conversion ... from 'int'"). Seed
    // it from the per-index vars, exactly as fa.cc's prim_make path seeds
    // its dynamic-length containers from the source element.
    //
    // Seeded from `atv`, NOT from `iv`. Both carry the same value -- the
    // chain is av -> atv -> iv -- but `iv` is CS-contoured and `gelem` is
    // too, so `flow_vars(iv, gelem)` is a raw CS -> CS flow edge, which
    // `compute_setters` asserts against ("assert(x->contour_is_entry_set)"
    // over an AVar's backward list). `atv` is the ES-contoured temp this
    // loop already makes and already calls set_container on, so it is the
    // trampoline `vector_elems` builds by hand for exactly this reason.
    // Latent until something walked the element's setters: surfaced by
    // ifa/132's PYC_SLOTARITY (since deleted), which set no_static_arity on
    // far more CreationSets and aborted `quameon` inside compute_setters.
    if (cs->no_static_arity)
      if (AVar *gelem = get_element_avar(cs)) flow_vars(atv, gelem);
  }
}



// issues/220: is `make`'s kind a class VALUE (a constructor's `cls`, which
// a subclass inherits) rather than a type named in place? The value's
// classes are known only as it flows, so its transfer is re-run with it
// (add_prim_send_constraints), where a type kind is set up once here.
bool make_kind_is_value(PNode *p) { return p->rvals.n > 2 && p->rvals[2]->sym->type_kind == Type_NONE; }

void prim_make_constraints(PNode *p, EntrySet *es) {
  AVar *container = make_AVar(p->lvals[0], es);
  Sym *kind = p->rvals[2]->sym;
  int start = 3;
  int l = p->rvals.n - start;
  fill_tvals(es->fun, p, l);
  if (!make_kind_is_value(p)) {
    if (kind->is_meta_type && kind->meta_type) kind = kind->meta_type;  // a class value as a constant
    make_kind(p, es, kind, container, &p->rvals, 0, start, 0, l);
    return;
  }
  // One instance per class the value may be: a class value is exact (the
  // meta sym's value CreationSet, make_class_value_type), so `cls` in
  // X's inherited constructor called as Y(...) makes a Y, as in CPython.
  AVar *k = make_AVar(p->rvals[2], es);
  for (CreationSet *cs : k->out->sorted) {
    Sym *cls = cs->sym->is_meta_type ? cs->sym->meta_type : nullptr;
    if (cls && cls->type_kind != Type_NONE)
      make_kind(p, es, cls, container, &p->rvals, 0, start, 0, l);
    else
      type_violation(ATypeViolation_kind::PRIMITIVE_ARGUMENT, k, make_AType(cs), container);
  }
}

void vector_elems(int rank, PNode *p, AVar *ae, AVar *elem, AVar *container, int n) {
  AVar *e = ae;
  if (!e->contour_is_entry_set) {
    p->tvals.fill(++n);
    assert(container->contour_is_entry_set);
    EntrySet *es = (EntrySet *)container->contour;
    if (p->tvals[n - 1])
      e = make_AVar(p->tvals[n - 1], es);
    else {
      Sym *s = new_Sym();
      s->nesting_depth = es->fun->sym->nesting_depth + 1;
      assert(!e->var->sym->is_lvalue);
      s->in = es->fun->sym;
      Var *v = new Var(s);
      s->var = v;
      p->tvals[n - 1] = v;
      es->fun->fa_all_Vars.add(v);
      e = make_AVar(v, es);
    }
    flow_vars(ae, e);
  }
  set_container(e, container);
  if (rank > 0) {
    for (CreationSet *cs : e->out->sorted) {
      if (!is_tuple_instance_cs(cs))
        flow_vars(e, elem);
      else {
        e->arg_of_send.add(container);
        for (AVar *av : cs->vars) vector_elems(rank - 1, p, av, elem, container, n + 1);
      }
    }
  } else
    flow_vars(e, elem);
}

void prim_make_vector_constraints(PNode *p, EntrySet *es) {
  int base = p->rvals[0]->sym == sym_primitive ? 4 : 3;
  AVar *container = make_AVar(p->lvals[0], es);
  AVar *vector = make_AVar(p->rvals[base - 2], es);
  AVar *element_type = make_AVar(p->rvals[base - 1], es);
  CreationSet *cs = creation_point(container, vector->var->sym->meta_type);
  AVar *elem = get_element_avar(cs);
  update_gen(elem, element_type->var->sym->meta_type->abstract_type);
  if (p->rvals.n > base) {
    int rank = 0;
    p->rvals[base]->sym->imm_int(&rank);
    for (int i = 0; i < p->rvals.n - (base + 1); i++) {
      Var *v = p->rvals[base + i];
      AVar *av = make_AVar(v, es);
      vector_elems(rank, p, av, elem, container);
    }
  }
}

// The temporary holding position i of the closure made at `pn` in `es`.
static AVar *closure_tval(PNode *pn, EntrySet *es, int i) {
  if (pn->tvals.n <= i) pn->tvals.fill(i + 1);
  if (!pn->tvals[i]) {
    // A temporary of es->fun, so its own Sym at es->fun's depth + 1, as
    // fill_tvals makes one. Borrowing av's Sym gave it av's nesting depth,
    // and av is often a CreationSet member from an unrelated scope (on
    // shedskin, a `func` three scopes deep read by `node.func` at depth 1
    // while `node` was a wide union): make_AVar then read es->display at a
    // depth es->fun has nothing to do with, past its end (null, the `es`
    // assertion in unique_AVar; issues/196).
    Sym *s = new_Sym();
    s->nesting_depth = es->fun->sym->nesting_depth + 1;
    s->in = es->fun->sym;
    pn->tvals[i] = new Var(s);
    s->var = pn->tvals[i];
    pn->tvals[i]->is_internal = 1;
    es->fun->fa_all_Vars.add(pn->tvals[i]);
    fa_internal_vars.add(pn->tvals[i]);
  }
  return make_AVar(pn->tvals[i], es);
}

static void make_closure_var(AVar *av, EntrySet *es, CreationSet *cs, AVar *result, int add, int i) {
  AVar *iv = unique_AVar(av->var, cs);
  PNode *pn = result->var->def;
  AVar *cav = closure_tval(pn, es, i);
  flow_vars(av, cav);
  set_container(cav, result);
  flow_var_to_var(cav, iv);
  if (add)
    cs->vars.add(iv);
  else if (i < cs->vars.n && cs->vars[i] != iv)
    // The closure CS persists across analysis passes (it's cached in
    // the result AVar's cs_map), but each pass clears all AVar state
    // and re-derives it. `iv` is keyed by `av->var`, while consumers
    // (partial_application's `fun = cs->vars[0]`, argument unpacking)
    // read the *positional* slots created by whichever pass/path
    // built the CS. If the Var carrying this field's value differs
    // from the one that created vars[i] (e.g. the receiver CS was
    // split between passes, so the method now arrives via a
    // different field Var; or the method-path vs selector-path
    // ordering changed), the flow above lands in an orphan AVar and
    // vars[i] stays bottom -- the closure's call site then sees an
    // empty fun slot, never completes, and remove_unused_closures()
    // strips the closure entirely (issue 030's "void/dead result
    // vars" fixpoint failure). Keep the positional slot fed no
    // matter which Var carries the value this pass.
    flow_var_to_var(cav, cs->vars[i]);
}

static void make_closure_var(Var *v, EntrySet *es, CreationSet *cs, AVar *result, int add, int i) {
  make_closure_var(make_AVar(v, es), es, cs, result, add, i);
}

void make_closure(AVar *result) {
  assert(result->contour_is_entry_set);
  PNode *pn = result->var->def;
  CreationSet *cs = creation_point(result, sym_closure);
  int add = !cs->vars.n;
  EntrySet *es = (EntrySet *)result->contour;
  pn->tvals.fill(pn->rvals.n);
  for (int i = 0; i < pn->rvals.n; i++) make_closure_var(pn->rvals[i], es, cs, result, add, i);
}

void make_period_closure(AVar *result, AVar *a, Vec<AVar *> &args) {
  assert(result->contour_is_entry_set);
  PNode *pn = result->var->def;
  CreationSet *cs = creation_point(result, sym_closure);
  flow_var_type_permit(result, make_AType(cs));
  EntrySet *es = (EntrySet *)result->contour;
  pn->tvals.fill(args.n);
  int add = !cs->vars.n;
  make_closure_var(a, es, cs, result, add, 0);
  for (int i = 0; i < args.n; i++) make_closure_var(args[i], es, cs, result, add, i + 1);
}

// for send nodes, add simple constraints which do not depend
// on the computed types (compare to add_send_edgse_pnodes)
static void add_send_constraints(PNode *p, EntrySet *es) {
  if (p->prim) {
    int start = 1;
    // return constraints
    for (int i = 0; i < p->lvals.n; i++) {
      int ii = i;
      if (p->prim->nrets < 0 || p->prim->nrets <= i) ii = -p->prim->nrets - 1;  // last
      switch (p->prim->ret_types[ii]) {
        case PRIM_TYPE_ANY:
          break;
        case PRIM_TYPE_STRING:
          update_gen(make_AVar(p->lvals[i], es), fa->type_world.string_type);
          break;
        case PRIM_TYPE_SIZE:
          update_gen(make_AVar(p->lvals[i], es), fa->type_world.size_type);
          break;
        case PRIM_TYPE_BOOL:
        case PRIM_TYPE_ANY_NUM_AB:
        case PRIM_TYPE_ANY_NUM_A:
        case PRIM_TYPE_ANY_NUM_B:
        case PRIM_TYPE_ANY_INT_A:
        case PRIM_TYPE_A: {
          for (int j = start; j < p->rvals.n; j++)
            if (j - start != p->prim->pos) {
              AVar *av = make_AVar(p->rvals[j], es), *res = make_AVar(p->lvals.v[0], es);
              av->arg_of_send.add(res);
            }
          break;
        }
        default:
          assert(!"case");
          break;
      }
    }
    // specifics
    switch (p->prim->index) {
      default:
        break;
      case P_prim_reply:
        fill_rets(es, p->rvals.n - 3);
        for (int i = 3; i < p->rvals.n; i++) {
          AVar *r = make_AVar(p->rvals[i], es);
          if (es->fun->sym->is_generator) es->rets[i - 3]->widen_constants = 1;
          flow_vars(r, es->rets[i - 3]);
          // issues/114: a GENERATOR's return may never be a singleton
          // constant, however certain FA is of the value.
          //
          // For every other function, "FA proved the return is 5" and
          // "the C call produces 5" are the same statement. For a
          // generator they are not: the backends discard the emitted
          // return entirely and hand back the coroutine handle instead
          // (cg.cc's `return (%s)(uintptr_t)__g_1014.handle.address()`,
          // and cg_emit_llvm.cc's counterpart), while fn->ret carries
          // whatever the body's yields and returns put there -- a type
          // channel, not a value. So a body that yields ONE constant
          // (`yield 1`, then a raise or a fall-through) looked like a
          // function certain to return 1, and dead.cc's get_constant
          // let every consumer inline that literal in place of the
          // handle: the generator object was built around the address
          // 1 and the first resume segfaulted, with nothing visibly
          // wrong in the emitted C.
          //
          // Unioning in the constant's own abstract type is enough --
          // two distinct CreationSets is exactly what get_constant
          // refuses to fold -- and it costs nothing else: the widened
          // arm is the type the constant already had. Done here rather
          // than at the fold because SSU gives the call's result and
          // each later use separate Vars AND separate Syms, so there is
          // no single downstream thing to exempt; the type is.
          //
          // It is a flow transform on the return AVar (widen_constants,
          // applied in update_in), not an update_gen of `r->out` here: the
          // walk can reach this reply before `r` has its value, and that
          // snapshot then widened nothing. It used to be rescued only by
          // the post-inlining re-analysis skipping its reset.
          //
          // Same root as issues/022's P_prim_await liveness exception:
          // a coroutine handle is not a value the optimizer may reason
          // about through its contents.
        }
        break;
      case P_prim_make:
        prim_make_constraints(p, es);
        break;
      case P_prim_vector:
        prim_make_vector_constraints(p, es);
        break;
    }
  }
}

static void get_AEdges(Fun *f, PNode *p, EntrySet *from, AVar *a0, Vec<AEdge *> &edges) {
  CreationSet *closure = closure_of_captured(a0);
  Vec<AEdge *> *ve = from->out_edge_map.get(p);
  if (!ve) from->out_edge_map.put(p, (ve = new Vec<AEdge *>));
  for (AEdge *e : *ve) if (e) {
    if (f == e->fun && e->closure == closure) edges.add(e);
  }
  // Issue 035: ve is a hash set — when several split-product edges
  // exist for this (pnode, fun), its iteration order follows heap
  // layout, and make_AEdges ENQUEUES in this order, making the
  // whole flow schedule (and AVar id assignment) run-dependent.
  qsort_by_id(edges);
  if (!edges.n) {
    AEdge *e = new_AEdge(f, p, from);
    e->closure = closure;
    ve->set_add(e);
    edges.add(e);
  }
}

static void record_arg(PNode *pn, CreationSet *cs, AVar *a, Sym *s, AEdge *e, MPosition &p) {
  MPosition *cp = cannonicalize_mposition(p);
  e->args.put(cp, a);
  AType *t = type_intersection(a->out, e->match->formal_filters.get(cp));
  e->initial_types.put(cp, t->type);
  if (s->is_pattern) {
    for (CreationSet *cs : t->sorted) {
      if (s->has.n != cs->vars.n) {
        // Arity mismatch between a pattern formal and an actual's
        // CS is user-reachable input, not an internal invariant
        // (survey S2) -- report it instead of aborting.
        type_violation(ATypeViolation_kind::MATCH, a, make_AType(cs), nullptr);
        continue;
      }
      p.push(1);
      for (int i = 0; i < s->has.n; i++) {
        record_arg(pn, cs, cs->vars[i], s->has.v[i], e, p);
        p.inc();
      }
      p.pop();
    }
  }
}

static void record_args_rets(AEdge *e, Vec<AVar *> &a) {
  if (!e->args.n) {
    MPosition p;
    p.push(1);
    // ifa/issues/055: the loop is over the callee's FORMALS but indexes
    // the caller's ACTUALS, and the two need not agree -- a callee with
    // default parameters is legitimately reached by a call that supplies
    // fewer (measured on kmeanspp: `__eq__` with has.n=5 entered with
    // a.n=3, so a[3] read past the end and record_arg dereferenced null).
    // A formal with no actual has nothing to record; the default wrapper
    // is what supplies it. Latent -- it needs a dispatch that reaches
    // such a callee directly, which is why it only surfaced once
    // PYC_PROMOTE_FIRST changed which paths are reached.
    for (int i = 0; i < e->fun->sym->has.n && i < a.n; i++) {
      if (!a.v[i]) { p.inc(); continue; }
      record_arg(e->pnode, 0, a.v[i], e->fun->sym->has.v[i], e, p);
      p.inc();
    }
  }
  if (!e->rets.n) {
    for (int i = 0; i < e->pnode->lvals.n; i++) e->rets.add(make_AVar(e->pnode->lvals[i], e->from));
  }
}

static void make_AEdges(Match *m, PNode *p, EntrySet *from, Vec<AVar *> &args) {
  Vec<AEdge *> edges;
  get_AEdges(m->fun, p, from, args.n ? args[0] : nullptr, edges);
  for (AEdge *e : edges) {
    if (!e->match)
      e->match = m;
    else
      e->match->merge(m);
    record_args_rets(e, args);
    if (!e->in_edge_worklist) {
      e->in_edge_worklist = 1;
      fa->edge_worklist.enqueue(e);
    }
  }
}

// returns 1 if any are partial, 0 if some matched and -1 if none matched
int all_applications(PNode *p, EntrySet *es, AVar *a0, Vec<AVar *> &args, Vec<cchar *> &names, int is_closure, Partial_kind partial, PNode *visibility_point, Vec<CreationSet *> *closures) {
  if (!visibility_point) visibility_point = p;
  int incomplete = -2;
  a0->arg_of_send.add(make_AVar(p->lvals[0], es));
  for (CreationSet *cs : a0->out->sorted) switch (
      application(p, es, a0, cs, args, names, is_closure, partial, visibility_point, closures)) {
    case -1:
      if (incomplete < 0) incomplete = -1;
      break;
    case 0:
      if (incomplete < 0) incomplete = 0;
      break;
    case 1:
      incomplete = 1;
      break;
  }
  return incomplete;
}

// ifa/221 (PYC_BOUNDSITE=1, temporary): a bound method that is only ever
// called -- `x.f(args)`, the period's result moved straight into the callee
// position of the next send -- gets ONE marker CreationSet per site instead of
// a closure per (site x contour). The call resolves the (method, receiver)
// pairs in its own contour (per-contour [fun, self] temporaries), so the receiver stays
// paired with the arguments of the same contour, and no per-contour closure
// type ever reaches the matcher. The marker has no vars and no defs.
static int boundsite_on() {
  static int on = -1;
  if (on < 0) on = getenv("PYC_BOUNDSITE") ? atoi(getenv("PYC_BOUNDSITE")) : 0;
  return on;
}
static std::map<PNode *, int> *bound_site_class = new std::map<PNode *, int>;
static std::map<PNode *, CreationSet *> *bound_markers = new std::map<PNode *, CreationSet *>;
static std::map<CreationSet *, PNode *> *bound_marker_site = new std::map<CreationSet *, PNode *>;
// The receiver temporaries of bound sites: a closure's receiver field is
// checked for BOXING like any CreationSet member, so these are too.
static std::set<Var *> *bound_recv_vars = new std::set<Var *>;

// The shape the inliner's INLINE_CLOSURE rewrite accepts (inline.cc,
// is_simple_closure_create): the result's one use is the next node, through
// single-use MOVEs, and that node is a non-primitive send calling it.
bool bound_call_site(PNode *pp) {
  if (!boundsite_on() || !pp || !pp->prim || pp->prim->index != P_prim_period || pp->lvals.n != 1 ||
      pp->code->partial == Partial_NEVER || pp->rvals.n < 4)
    return false;
  auto it = bound_site_class->find(pp);
  if (it != bound_site_class->end()) return it->second;
  bool ok = false;
  Var *v = pp->lvals[0];
  PNode *s = pp->cfg_succ.n ? pp->cfg_succ[0] : nullptr;
  if (v && v->uses.n == 1 && v->uses[0] == s) {
    while (s && s->code->kind == Code_MOVE && s->rvals.n && s->rvals[0] == v && s->lvals.n) {
      v = s->lvals[0];
      PNode *next = s->cfg_succ.n ? s->cfg_succ[0] : nullptr;
      if (v->uses.n != 1 || v->uses[0] != next) { s = nullptr; break; }
      s = next;
    }
    if (s && s->code->kind == Code_SEND && !s->prim && s->rvals.n && s->rvals[0] == v) {
      ok = true;
      for (int i = 1; i < s->rvals.n; i++) if (s->rvals[i] == v) ok = false;
    }
  }
  (*bound_site_class)[pp] = ok;
  return ok;
}

static PNode *bound_site_of(CreationSet *cs) {
  if (!cs || cs->sym != sym_closure || cs->defs.n || cs->vars.n) return nullptr;
  auto it = bound_marker_site->find(cs);
  return it == bound_marker_site->end() ? nullptr : it->second;
}

bool bound_site_marker_type(Sym *t) {
  if (!t || t->type_kind != Type_FUN || t->fun || t->has.n) return false;
  for (CreationSet *cs : t->creators) if (cs && bound_site_of(cs)) return true;
  return false;
}

void flow_bound_marker(AVar *result) {
  PNode *pp = result->var->def;
  CreationSet *&cs = (*bound_markers)[pp];
  if (!cs) {
    cs = new CreationSet(sym_closure);
    cs->creation_var = result->var;
    sym_closure->creators.add(cs);
    (*bound_marker_site)[cs] = pp;
  }
  // In the AVar's cs_map, as a creation point's CS is: clone derives
  // PNode::creates from it, which the inliner and codegen read as "this node
  // makes a closure".
  if (!result->cs_map) result->cs_map = new CSMap;
  result->cs_map->put(sym_closure, cs);
  AType *t = make_AType(cs);
  flow_var_type_permit(result, t);
  update_gen(result, t);
}

static AVar *closure_tval(PNode *pn, EntrySet *es, int i);

// Union one bound pair into the site's per-contour [fun, self] temporaries,
// the AVars make_closure_var would flow into a closure's vars.
void flow_bound_pair(AVar *result, AVar *fun, AVar *recv) {
  EntrySet *es = (EntrySet *)result->contour;
  PNode *pp = result->var->def;
  AVar *f = closure_tval(pp, es, 0), *r = closure_tval(pp, es, 1);
  // The receiver may carry the frontend's static-dispatch aspect
  // (`Base.method(self)`, issue 027; super()): a closure keeps the
  // receiver's own Var and so its Sym's aspect, so this temporary must too.
  if (Sym *asp = pp->rvals[1]->sym ? pp->rvals[1]->sym->aspect : nullptr) r->var->sym->aspect = asp;
  bound_recv_vars->insert(r->var);
  if (!r->var->sym->ast) r->var->sym->ast = pp->code->ast;  // diagnostics name the site
  flow_vars(fun, f);
  set_container(f, result);
  flow_vars(recv, r);
  set_container(r, result);
}

// The receivers a call binds through its callee: a closure's captured values,
// or, for a bound-site marker, the site's receiver temporary in `es`.
void bound_receivers(AVar *callee, EntrySet *es, Vec<AVar *> &out) {
  if (!callee || !callee->out) return;
  for (CreationSet *c : callee->out->sorted) {
    if (!c || c->sym != sym_closure) continue;
    if (PNode *pp = bound_site_of(c)) {
      if (pp->tvals.n > 1 && pp->tvals[1]) {
        AVar *r = make_AVar(pp->tvals[1], es);
        if (!out.in(r)) out.add(r);
      }
    } else
      for (AVar *bv : c->vars) if (bv && !out.in(bv)) out.add(bv);
  }
}

// A call through a marker: partial_application for a closure of [fun, self],
// reading the site's temporaries in the calling contour (the period's result
// is a local of the same function, so the call runs in the period's ES).
static int bound_application(PNode *p, EntrySet *es, CreationSet *cs, PNode *pp, Vec<AVar *> &args,
                             Vec<cchar *> &names, Partial_kind partial, Vec<CreationSet *> *closures) {
  AVar *result = make_AVar(p->lvals[0], es);
  AVar *fun = closure_tval(pp, es, 0), *recv = closure_tval(pp, es, 1);
  recv->arg_of_send.add(result);
  Vec<AVar *> a;
  a.copy(args);
  a.add(recv);
  Vec<cchar *> n;
  n.fill(args.n + 2);
  if (pp->rvals.n == 2)
    for (int i = 0; i < pp->code->names.n; i++) n[i] = pp->code->names.v[i];
  for (int i = 1; i < names.n; i++) n[2 + i - 1] = names.v[i];
  assert(!names.n || !names[0]);
  int r = all_applications(p, es, fun, a, n, 1, partial, pp, closures);
  if (!r) cs->closure_used = 1;
  return r;
}

static int partial_application(PNode *p, EntrySet *es, CreationSet *cs, Vec<AVar *> &args, Vec<cchar *> &names,
                               Partial_kind partial, PNode *visibility_point, Vec<CreationSet *> *closures) {
  AVar *result = make_AVar(p->lvals[0], es);
  assert(result->var->def == p);
  AVar *fun = cs->vars[0];
  Vec<AVar *> a;
  a.copy(args);
  PNode *def = cs->defs[0]->var->def;
  for (int i = cs->vars.n - 1; i >= 1; i--) {
    cs->vars[i]->arg_of_send.add(result);
    a.add(cs->vars[i]);
  }
  // Names line up with the argument vector function_dispatch builds from
  // `a`: [fun, captured values..., call args...]. The closure captured
  // `cs->vars.n` values (fun included), so the call's i-th argument sits at
  // `cs->vars.n + i - 1`. This used `def->rvals.n`, the arity of the PNode
  // that MADE the closure, which equals `cs->vars.n` for a partial
  // application but not for a bound method: there `def` is the `obj.f`
  // period send, rvals [__operator, obj, ., f] = 4 against the closure's
  // [fun, self] = 2. Every keyword argument to a METHOD therefore bound two
  // slots late, and pattern matching resolved it to the previous formal:
  // `s.f(1, reason_txt="x")` with `def f(self, lit, reason=None,
  // reason_txt=None)` put "x" in `reason` and left `reason_txt` None --
  // silently (shedskin_examples/sat, where a str reached `cause.cacl_reason`).
  Vec<cchar *> n;
  n.fill(args.n + cs->vars.n);
  if (def->rvals.n == cs->vars.n)
    for (int i = 0; i < def->code->names.n; i++) n[i] = def->code->names.v[i];
  for (int i = 1; i < names.n; i++) n[cs->vars.n + i - 1] = names.v[i];
  assert(!names.n || !names[0]);
  assert(cs->defs.n == 1);
  Vec<CreationSet *> c;
  if (closures) {
    if (closures->set_in(cs)) {
      type_violation(ATypeViolation_kind::CLOSURE_RECURSION, cs->vars[0], nullptr, result, nullptr);
      return 0;
    }
  } else
    closures = &c;
  closures->set_add(cs);
  // pyc issues/250: an attribute read that may bind a class's own value for
  // some receivers and the selector for others (period_bindings) keeps the
  // two pairs apart. The closure's fields hold the union of each, which would
  // pair a base's method with a class that hides it.
  EntrySet *des = (EntrySet *)cs->defs[0]->contour;
  int r;
  if (!(def->prim && def->prim->index == P_prim_period && cs->vars.n == 2 && def->tvals.n > 7 && def->tvals[7] &&
        make_AVar(def->tvals[7], des)->restrict))
    r = all_applications(p, es, fun, a, n, 1, partial, def, closures);
  else {
    fun->arg_of_send.add(result);
    r = -2;
    static const int pairs[2][2] = {{5, 4}, {6, 7}};  // the value and its receivers, the selector and its
    for (auto &pr : pairs) {
      AVar *f = make_AVar(def->tvals[pr[0]], des), *recv = make_AVar(def->tvals[pr[1]], des);
      flow_vars(cs->vars[0], f);
      flow_vars(cs->vars[1], recv);
      f->arg_of_send.add(result);
      recv->arg_of_send.add(result);
      a[a.n - 1] = recv;
      int x = all_applications(p, es, f, a, n, 1, partial, def, closures);
      if (x > r) r = x;
    }
  }
  if (!r) cs->closure_used = 1;
  return r;
}

// issues/196 probe: PYC_DBG_MATCHCOST=1 times every function_dispatch per
// call site and prints the costliest sites at each pass end
// (dbg_matchcost_report): calls, time, the widest argument union seen
// (CreationSets summed over the arguments), the caller and the selector.
// Which path the last function_dispatch_ took: 1 the memo (dispatch_unchanged),
// 2 its witness rule, 3 the standing path, 4 a full pattern_match.
static int matchcost_kind = 0;
struct MatchCostStat {
  long calls = 0, full = 0, full_repeat = 0;
  double secs = 0, full_secs = 0;
  int max_width = 0;
  EntrySet *es = nullptr;
  AVar *a0 = nullptr;
};
static std::map<PNode *, MatchCostStat> matchcost;
static int matchcost_on() {
  static int on = -1;
  if (on < 0) {
    on = getenv("PYC_DBG_MATCHCOST") ? 1 : 0;
    if (on) GC_start_performance_measurement();
  }
  return on;
}
// Per pass: dispatches by path, and how often one call site ran a FULL match
// again in the same pass (its unions grew, or the memo missed).
static long mc_kind_n[5], mc_kind_ms[5];
static double mc_kind_secs[5];
static std::map<PNode *, long> mc_full_per_site;
static void dbg_matchcost_report(bool clear = true) {
  if (!matchcost_on() || matchcost.empty()) return;
  std::vector<std::pair<double, PNode *>> order;
  double total = 0;
  long calls = 0;
  for (auto &kv : matchcost) order.push_back({kv.second.secs, kv.first}), total += kv.second.secs, calls += kv.second.calls;
  std::sort(order.rbegin(), order.rend());
  {
    long h[6] = {0, 0, 0, 0, 0, 0};  // full matches per site: 1, 2-5, 6-20, 21-100, 101-1000, >1000
    long sites = 0, fulls = 0, maxr = 0;
    for (auto &kv : mc_full_per_site) {
      long n = kv.second;
      sites++, fulls += n, maxr = std::max(maxr, n);
      h[n <= 1 ? 0 : n <= 5 ? 1 : n <= 20 ? 2 : n <= 100 ? 3 : n <= 1000 ? 4 : 5]++;
    }
    fprintf(stderr,
            "MATCHKIND p=%d%s memo=%ld/%.1fs witness=%ld/%.1fs standing=%ld/%.1fs full=%ld/%.1fs | full sites=%ld "
            "per-site max=%ld hist[1,2-5,6-20,21-100,101-1000,>1000]=%ld,%ld,%ld,%ld,%ld,%ld\n",
            analysis_pass, clear ? "" : " (mid-pass)", mc_kind_n[1], mc_kind_secs[1], mc_kind_n[2], mc_kind_secs[2],
            mc_kind_n[3], mc_kind_secs[3], mc_kind_n[4], mc_kind_secs[4], sites, maxr, h[0], h[1], h[2], h[3], h[4],
            h[5]);
    (void)fulls;
  }
  fprintf(stderr, "MATCHCOST p=%d%s sites=%d calls=%ld secs=%.2f ess=%d css=%d all_css=%d gc_no=%lu gc_ms=%lu\n",
          analysis_pass, clear ? "" : " (mid-pass)", (int)order.size(), calls, total, fa->ess.n, fa->css.n,
          fa->all_creation_sets.n, (unsigned long)GC_get_gc_no(), GC_get_full_gc_total_time());
  for (int i = 0; i < (int)order.size() && i < 25; i++) {
    PNode *pn = order[i].second;
    MatchCostStat &st = matchcost[pn];
    cchar *sel = "?";
    if (st.a0 && st.a0->out)
      for (CreationSet *c : st.a0->out->sorted)
        if (c && c->sym && c->sym->name) { sel = c->sym->name; break; }
    Code *c = pn->code;
    fprintf(stderr, "  MATCHCOST%s %8.2fs calls=%7ld full=%6ld (%7.2fs) width<=%4d in=%s sel=%s at %s:%d\n",
            clear ? "" : "-MID", st.secs, st.calls, st.full, st.full_secs, st.max_width,
            st.es && st.es->fun && st.es->fun->sym && st.es->fun->sym->name ? st.es->fun->sym->name : "?", sel,
            c && c->filename() ? c->filename() : "?", c ? c->line() : 0);
  }
  if (clear) {
    matchcost.clear();
    mc_full_per_site.clear();
    for (int k = 0; k < 5; k++) mc_kind_n[k] = 0, mc_kind_secs[k] = 0;
  }
}
// issues/196 probe: PYC_DBG_HEAPLIVE=1 -- at each pass end, a full collection
// and then the live heap and the bytes each structure that survives a pass
// holds, so the growth from pass to pass can be attributed. Sizes are GC
// object sizes (GC_size), so they are what the collector traces.
extern size_t gc_obj_bytes(const void *p);
extern std::unordered_map<void *, int> *hl_known;
extern int hl_cat;
extern void match_cache_census(AVar *send, long *n, long *bytes);
extern int mc_pass_epoch;
extern long match_cache_evict(AVar *send, int min_epoch);
extern long mc_age_n[5], mc_age_matches[5], mc_sample_n;
extern std::unordered_map<uint64_t, int> *mc_sample_distinct;
template <class V>
static size_t hl_vec_bytes(V &v) {
  return v.v != v.e ? gc_obj_bytes(v.v) : 0;
}
static void foreach_var(void (*pfn)(Var *));
static long hl_n_avar, hl_b_avar, hl_mc_n[4], hl_mc_b[4];
static Vec<AVar *> *hl_seen;
static void hl_avar(AVar *av) {
  for (; av; av = av->lvalue) {
    if (hl_seen->set_in(av)) return;
    hl_seen->set_add(av);
    hl_n_avar++;
    hl_b_avar += gc_obj_bytes(av) + hl_vec_bytes(av->backward) + hl_vec_bytes(av->forward) +
                 hl_vec_bytes(av->arg_of_send.asset) + hl_vec_bytes(av->arg_of_send.asvec);
    if (av->cs_map) hl_b_avar += gc_obj_bytes(av->cs_map) + hl_vec_bytes(*av->cs_map);
    match_cache_census(av, hl_mc_n, hl_mc_b);
  }
}
static void hl_var(Var *v) {
  hl_b_avar += hl_vec_bytes(v->avars);
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) hl_avar(v->avars[i].value);
}
static void dbg_heaplive_report() {
  static int on = -1;
  if (on < 0) on = getenv("PYC_DBG_HEAPLIVE") ? 1 : 0;
  if (!on) return;
  auto t0 = std::chrono::steady_clock::now();
  GC_gcollect();
  double gc_secs = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
  size_t heap = GC_get_heap_size(), freeb = GC_get_free_bytes(), unm = GC_get_unmapped_bytes();
  size_t live = heap - freeb - unm;
  std::unordered_map<void *, int> known;
  known.reserve(1 << 22);
  hl_known = &known;
  Vec<AVar *> seen;
  hl_seen = &seen;
  hl_n_avar = hl_b_avar = 0;
  for (int k = 0; k < 4; k++) hl_mc_n[k] = hl_mc_b[k] = 0;
  for (int k = 0; k < 5; k++) mc_age_n[k] = mc_age_matches[k] = 0;
  mc_sample_n = 0;
  std::unordered_map<uint64_t, int> distinct;
  mc_sample_distinct = &distinct;
  hl_cat = 1;
  foreach_var(hl_var);
  for (CreationSet *cs : fa->all_creation_sets)
    if (cs) for (AVar *v : cs->vars) hl_avar(v);
  for (AEdge *e : fa->all_aedges)
    if (e) form_MPositionAVar(x, e->filtered_args) hl_avar(x->value);
  // Canonical ATypes and the operation caches hung on them, which nothing clears.
  Vec<AType *> ats;
  fa->type_world.cannonical_atypes.get_elements(ats);
  long n_at = 0, b_at = 0, n_opc = 0, b_opc = 0;
  for (AType *t : ats) {
    if (!t) continue;
    n_at++;
    hl_cat = 2;
    b_at += gc_obj_bytes(t) + hl_vec_bytes(*t) + hl_vec_bytes(t->sorted);
    n_opc += t->union_map.count() + t->intersection_map.count() + t->diff_map.count() + t->coerce_map.count();
    hl_cat = 3;
    b_opc += hl_vec_bytes(t->union_map) + hl_vec_bytes(t->intersection_map) + hl_vec_bytes(t->diff_map) +
             hl_vec_bytes(t->coerce_map);
  }
  hl_cat = 2;
  b_at += hl_vec_bytes(fa->type_world.cannonical_atypes);
  Vec<ATypeFold *> folds;
  fa->type_world.type_fold_cache.get_elements(folds);
  long n_e = 0, b_e = 0;
  hl_cat = 4;
  for (AEdge *e : fa->all_aedges)
    if (e) n_e++, b_e += gc_obj_bytes(e) + hl_vec_bytes(e->args) + hl_vec_bytes(e->rets) + hl_vec_bytes(e->filtered_args);
  long b_es = 0, b_cs = 0;
  hl_cat = 5;
  for (EntrySet *es : fa->all_entry_sets)
    if (es)
      b_es += gc_obj_bytes(es) + hl_vec_bytes(es->args) + hl_vec_bytes(es->filters) + hl_vec_bytes(es->type_key) +
              hl_vec_bytes(es->edges) + hl_vec_bytes(es->out_edge_map) + hl_vec_bytes(es->display);
  hl_cat = 6;
  for (CreationSet *cs : fa->all_creation_sets)
    if (cs) b_cs += gc_obj_bytes(cs) + hl_vec_bytes(cs->vars) + hl_vec_bytes(cs->defs);
  const double M = 1 << 20;
  fprintf(stderr,
          "HEAPLIVE p=%d live=%.0fM heap=%.0fM gc=%.1fs | avars=%ld/%.0fM mc_entries=%ld/%.0fM mc_matches=%ld/%.0fM "
          "memos=%ld/%.0fM mc_index=%ld/%.0fM | atypes=%ld/%.0fM atype_opcache=%ld/%.0fM folds=%d | aedges=%ld/%.0fM "
          "ess=%d/%.0fM css=%d/%.0fM\n",
          analysis_pass, live / M, heap / M, gc_secs, hl_n_avar, hl_b_avar / M, hl_mc_n[0], hl_mc_b[0] / M, hl_mc_n[1],
          hl_mc_b[1] / M, hl_mc_n[2], hl_mc_b[2] / M, hl_mc_n[3], hl_mc_b[3] / M, n_at, b_at / M, n_opc, b_opc / M,
          folds.n, n_e, b_e / M, fa->all_entry_sets.n, b_es / M, fa->all_creation_sets.n, b_cs / M);
  mc_sample_distinct = nullptr;
  // Exact: every object the collection just marked, by size class, and the
  // largest single objects (a big Vec or hash table shows up here).
  struct Reach {
    size_t n = 0, bytes = 0, hn[12] = {}, hb[12] = {};
    std::unordered_map<void *, int> *known;
    size_t cat_b[16] = {}, cat_n[16] = {};
    size_t un_n[12] = {}, un_b[12] = {};
    std::pair<size_t, void *> top[8] = {};
  } reach;
  reach.known = &known;
  GC_alloc_lock();
  GC_enumerate_reachable_objects_inner(
      [](void *obj, size_t sz, void *cd) {
        Reach *r = (Reach *)cd;
        r->n++, r->bytes += sz;
        static const size_t lim[11] = {16, 32, 48, 64, 96, 128, 256, 512, 4096, 65536, 1 << 20};
        int k = 0;
        while (k < 11 && sz > lim[k]) k++;
        r->hn[k]++, r->hb[k] += sz;
        auto it = r->known->find(obj);
        int c = it == r->known->end() ? 0 : it->second;
        if (c >= 10) c -= 3;  // 10..13 -> 7..10
        r->cat_n[c]++, r->cat_b[c] += sz;
        if (!c) r->un_n[k]++, r->un_b[k] += sz;
        if (sz > r->top[7].first) {
          int i = 7;
          for (; i > 0 && sz > r->top[i - 1].first; i--) r->top[i] = r->top[i - 1];
          r->top[i] = {sz, obj};
        }
      },
      &reach);
  GC_alloc_unlock();
  hl_known = nullptr;
  {
    static const char *cn[11] = {"UNACCOUNTED", "avar", "atype", "atype-opcache", "aedge", "es",
                                 "cs", "mc-entry", "match", "memo", "mc-index"};
    fprintf(stderr, "HEAPCLASS p=%d", analysis_pass);
    for (int c = 0; c < 11; c++) fprintf(stderr, " %s=%zu/%.0fM", cn[c], reach.cat_n[c], reach.cat_b[c] / (double)(1 << 20));
    fprintf(stderr, " | unaccounted by size <=16,32,48,64,96,128,256,512,4K,64K,1M,>1M:");
    for (int k = 0; k < 12; k++) fprintf(stderr, " %zu/%.0fM", reach.un_n[k], reach.un_b[k] / (double)(1 << 20));
    fprintf(stderr, "\n");
  }
  fprintf(stderr,
          "MCAGE e=%d entries/matches: made-now=%ld/%ld hit-now=%ld/%ld idle1=%ld/%ld idle2-4=%ld/%ld idle5+=%ld/%ld | "
          "match sample %ld, distinct %zu\n",
          mc_pass_epoch, mc_age_n[0], mc_age_matches[0], mc_age_n[1], mc_age_matches[1], mc_age_n[2],
          mc_age_matches[2], mc_age_n[3], mc_age_matches[3], mc_age_n[4], mc_age_matches[4], mc_sample_n,
          distinct.size());
  fprintf(stderr, "HEAPREACH p=%d objs=%zu bytes=%.0fM | by size <=16,32,48,64,96,128,256,512,4K,64K,1M,>1M:",
          analysis_pass, reach.n, reach.bytes / M);
  for (int k = 0; k < 12; k++) fprintf(stderr, " %zu/%.0fM", reach.hn[k], reach.hb[k] / M);
  fprintf(stderr, " | largest:");
  for (auto &t : reach.top) if (t.first) fprintf(stderr, " %.1fM", t.first / M);
  fprintf(stderr, "\n");
}
static int function_dispatch_(PNode *p, EntrySet *es, AVar *a0, CreationSet *s, Vec<AVar *> &args, Vec<cchar *> &names,
                              int is_closure, Partial_kind partial, PNode *visibility_point);
int function_dispatch(PNode *p, EntrySet *es, AVar *a0, CreationSet *s, Vec<AVar *> &args, Vec<cchar *> &names,
                      int is_closure, Partial_kind partial, PNode *visibility_point) {
  if (!matchcost_on()) return function_dispatch_(p, es, a0, s, args, names, is_closure, partial, visibility_point);
  auto t0 = std::chrono::steady_clock::now();
  int r = function_dispatch_(p, es, a0, s, args, names, is_closure, partial, visibility_point);
  double dt = std::chrono::duration<double>(std::chrono::steady_clock::now() - t0).count();
  MatchCostStat &st = matchcost[p];
  st.calls++, st.secs += dt;
  int k = matchcost_kind >= 1 && matchcost_kind <= 4 ? matchcost_kind : 0;
  mc_kind_n[k]++, mc_kind_secs[k] += dt;
  if (k == 4) {
    st.full++, st.full_secs += dt;
    mc_full_per_site[p]++;
  }
  int w = a0 && a0->out ? a0->out->sorted.n : 0;
  for (AVar *x : args) if (x && x->out) w += x->out->sorted.n;
  if (w > st.max_width) st.max_width = w;
  if (!st.es) st.es = es, st.a0 = a0;
  // Inside a pass that does not end, a cumulative snapshot every 2 minutes.
  static auto last = std::chrono::steady_clock::now();
  auto now = std::chrono::steady_clock::now();
  if (std::chrono::duration<double>(now - last).count() > 120) last = now, dbg_matchcost_report(false);
  return r;
}
static int function_dispatch_(PNode *p, EntrySet *es, AVar *a0, CreationSet *s, Vec<AVar *> &args, Vec<cchar *> &names,
                              int is_closure, Partial_kind partial, PNode *visibility_point) {
  if (!visibility_point) visibility_point = p;
  matchcost_kind = 0;
  Vec<AVar *> a;
  int partial_result = 0;
  a.add(a0);
  for (int j = args.n - 1; j >= 0; j--) a.add(args[j]);
  Vec<Match *> matches;
  AVar *send = make_AVar(p->lvals[0], es);
  // ifa/207: a dispatch that decides nothing is not run; see
  // dispatch_unchanged. IFA_DISPMEMO=0 turns it off; =2 runs the matcher
  // behind every witness answer and reports any it would have got wrong.
  static int memo_on = getenv("IFA_DISPMEMO") ? atoi(getenv("IFA_DISPMEMO")) : 1;
  if (memo_on) {
    int remembered;
    int r = dispatch_unchanged(a, send, is_closure, partial, visibility_point, &remembered);
    if (r == 1) return matchcost_kind = 1, remembered;
    if (r == 2) {
      if (memo_on == 2) {
        static long checked = 0, mismatch = 0;
        static bool reg = false;
        if (!reg) reg = true, atexit([] { fprintf(stderr, "DISPMEMO witness checked=%ld MISMATCH=%ld\n", checked, mismatch); });
        Vec<Match *> chk;
        int n = pattern_match(a, names, send, is_closure, partial, visibility_point, chk);
        bool ok = n > 0;
        for (Match *m : chk) if (!m->is_partial && partial != Partial_ALWAYS) ok = false;
        checked++;
        if (!ok && ++mismatch <= 10) fprintf(stderr, "DISPMEMO WITNESS MISMATCH send=%d n=%d\n", send->id, n);
      }
      dispatch_remember(a, send, is_closure, partial, visibility_point, 1, nullptr);
      matchcost_kind = 2;
      return 1;
    }
  }
  match_timer.start();
  // ifa/207 step 2: a firing that brought no new verdict class needs no
  // matching; see standing_try.
  int standing = standing_mode();
  if (standing == 1) {
    Vec<Match *> admitted;
    if (standing_try(a, send, is_closure, partial, visibility_point, admitted, nullptr)) {
      for (Match *m : admitted) make_AEdges(m, p, es, a);
      match_timer.stop();
      if (memo_on) dispatch_remember(a, send, is_closure, partial, visibility_point, 0, nullptr);
      matchcost_kind = 3;
      return 0;
    }
  }
  matchcost_kind = 4;
  if (pattern_match(a, names, send, is_closure, partial, visibility_point, matches)) {
    for (Match *m : matches) {
      if (!m->is_partial && partial != Partial_ALWAYS)
        make_AEdges(m, p, es, a);
      else
        partial_result = 1;
    }
  }
  if (standing) {
    if (standing == 2 && matches.n) {
      Vec<Match *> unused;
      standing_try(a, send, is_closure, partial, visibility_point, unused, &matches);
    }
    standing_record(a, names, send, is_closure, partial, visibility_point, matches);
  }
  match_timer.stop();
  if (memo_on) dispatch_remember(a, send, is_closure, partial, visibility_point, matches.n ? partial_result : -1, &matches);
  return matches.n ? partial_result : -1;
}

static int application(PNode *p, EntrySet *es, AVar *a0, CreationSet *cs, Vec<AVar *> &args, Vec<cchar *> &names,
                       int is_closure, Partial_kind partial, PNode *visibility_point, Vec<CreationSet *> *closures) {
  if (PNode *pp = bound_site_of(cs)) return bound_application(p, es, cs, pp, args, names, partial, closures);
  if (sym_closure->implementors.set_in(cs->sym) && cs->defs.n)
    return partial_application(p, es, cs, args, names, partial, visibility_point, closures);
  return function_dispatch(p, es, a0, cs, args, names, is_closure, partial, visibility_point);
}

void type_violation(ATypeViolation_kind akind, AVar *av, AType *type, AVar *send, Vec<Fun *> *funs) {
  // Issue 009 investigation: env-gated one-line trace of every
  // call, suitable for diffing two runs. Emits the analysis pass,
  // the dedup key triple, and the AType hash so two runs can be
  // compared either by sequence or by set of unique triples.
  if (getenv("IFA_DEBUG_VIOLATIONS")) {
    fprintf(stderr, "VIOLATION pass=%d kind=%d av=%d send=%d type=%u\n",
            analysis_pass, (int)akind, av ? av->id : 0,
            send ? send->id : 0, type ? type->hash : 0u);
  }
  ATypeViolation *nv = new ATypeViolation(akind, av, send);
  ATypeViolation *v = fa->type_world.type_violation_hash.put(nv);
  // ChainHash::put returns null when `nv` is newly pushed into an
  // ALREADY-EXISTING bucket (a hash collision between two distinct
  // (kind, av, send) triples, no equal entry found) -- in that case
  // `nv` itself is the canonical entry, exactly as type_cannonicalize
  // handles the same `if (!tt) tt = t;` idiom. Without this guard the
  // `v->type` read below segfaults on the first hash collision among
  // type violations (found via shedskin adatron).
  if (!v) v = nv;
  if (!v->type)
    v->type = type;
  else
    v->type = type_union(v->type, type);
  if (funs) {
    if (v->funs)
      v->funs->set_union(*funs);
    else
      v->funs = new Vec<Fun *>(*funs);
  }
  fa->type_violations.set_add(v);
}

int type_violations_count() { return fa->type_violations.set_count(); }

static int make_rest_tuple(EntrySet *es, PNode *p, AVar *to, Vec<AVar *> &v, int vstart, int tvals) {
  int t = tvals;
  int l = v.n - vstart;
  tvals += l + 1;
  AVar *container = make_AVar(p->tvals[t], es);
  fill_tvals(es->fun, p, tvals);
  make_kind(p, es, sym_tuple, container, 0, &v, vstart, t + 1, l);
  flow_vars(container, to);
  return tvals;
}

Var **destruct(Var **lvals, int nlvals, AVar *r, Sym *t, AVar *result, int &tvars) {
  Var **lend = lvals + nlvals;
  int nlend = nlvals - t->has.n;
  EntrySet *es = (EntrySet *)result->contour;
  r->arg_of_send.add(result);
  if (t->has.n) {
    for (CreationSet *cs : r->out->sorted) {
      AVar *violation = nullptr;
      int r_tuple = sym_tuple->specializers.set_in(cs->sym->type) != 0;
      int t_tuple = sym_tuple->specializers.set_in(t) != 0;
      if (cs->sym->must_specialize->specializers.set_in(t) || (r_tuple && t_tuple)) {
        for (int i = 0; i < t->has.n; i++) {
          assert(t->has.v[i]->var == lvals[i]);
          AVar *l = make_AVar(lvals[i], es);
          AVar *av = nullptr;
          if (!t_tuple && t->has_name(i))
            av = cs->var_map.get(t->has_name(i));
          else if (t_tuple && i < cs->vars.n) {
            av = cs->vars[i];
            if (t->has[i]->is_rest) {
              assert(i == t->has.n - 1);
              tvars = make_rest_tuple(es, result->var->def, make_AVar(t->has[i]->var, es), cs->vars, i, tvars);
              goto Ldone;
            }
          }
          if (!av) {
            violation = make_AVar(t->has[i]->var, es);
            goto Lviolation;
          }
          flow_vars(av, l);
          lend = destruct(lend, nlend, av, t->has[i], result, tvars);
        }
        if (t->has.n > cs->vars.n) {
          if (t->has.n == cs->vars.n + 1 && t->has[t->has.n - 1]->is_rest)
            flow_vars(unique_AVar(sym_empty_tuple->var, GLOBAL_CONTOUR), make_AVar(t->has[t->has.n - 1]->var, es));
          else {
            violation = make_AVar(t->has[cs->vars.n]->var, es);
            goto Lviolation;
          }
        }
      Ldone:;
      } else {
      Lviolation:
        AVar *av = violation ? violation : r;
        if (!av->var->sym->name && t->name) av = r;
        if (!av->var->sym->name && cs->vars.n < t->has.n && t->has[cs->vars.n]->name)
          av = make_AVar(t->has[cs->vars.n]->var, es);
        if (!av->var->sym->name && cs->vars.n > t->has.n && t->has.n && t->has[t->has.n - 1]->name)
          av = make_AVar(t->has[t->has.n - 1]->var, es);
        type_violation(ATypeViolation_kind::MATCH, av, make_AType(cs), result);
      }
    }
  }
  return lend;
}

// A negative constant counts from the end, as codegen's record read does
// (cg.cc, `fidx += t->has.n`). Unnormalized, `u[-1]` on ("a", 2.5, 3) read
// every field here and typed as {str, float, int}, which nothing can hold.
bool get_obj_index(AVar *index, int *i, int n) {
  if (index->var->sym->type && index->var->sym->imm_int(i) == 0) {
    *i -= fa->tuple_index_base;
    if (*i < 0) *i += n;
    if (*i >= 0 && *i < n) return true;
  }
  if (index->out->n == 1 && index->out->v[0]->sym->is_constant)
    if (index->out->v[0]->sym->imm_int(i) == 0) {
      *i -= fa->tuple_index_base;
      if (*i < 0) *i += n;
      if (*i >= 0 && *i < n) return true;
    }
  return false;
}

AType *make_size_constant_type(int n) {
  Sym *t = size_constant(n);
  build_type_hierarchy();
  return make_abstract_type(t);
}

AType *make_constant(Immediate &imm, Sym *t) {
  Sym *c = imm_constant(imm, t);
  build_type_hierarchy();
  return make_abstract_type(c);
}

// merge adds the vars in cs but not in new_cs to new_cs.
// mix causes the vars from cs and new_cs to also flow to new_cs->element
// elide_source (issue 078, Option D): the raw Sym operand `cs`'s value
// came from, if the caller can identify one -- P_prim_clone passes the
// literal Sym referenced at its clone-source operand (p->rvals[o]->sym).
// When that Sym is a class's own prototype (cls->self), it may carry a
// non-empty clone_elides_fields (set by gen_class_pyda when the class's
// OWN __init__ unconditionally overwrites the field -- see issue 078)
// naming fields safe to skip copying into new_cs: the prototype Sym is
// never reachable from Python source, so this can only be non-null and
// non-empty for the __new__-synthesized clone(proto, t), never a user
// clone() call on some other, already-constructed instance -- checking
// cs->sym here instead would be wrong, since cs->sym is the CLASS Sym,
// identical for the prototype and for every other instance of the same
// class.
void structural_assignment(CreationSet *new_cs, CreationSet *cs, PNode *p, EntrySet *es, bool merge, bool mix, Sym *elide_source) {
  AVar *result = p->lvals.n ? make_AVar(p->lvals[0], es) : 0;
  AVar *elem = get_element_avar(cs);
  int o = elem ? 1 : 0;
  if (elem && new_cs->sym->element) {
    fill_tvals(es->fun, p, 1);
    AVar *tval = make_AVar(p->tvals[0], es);
    flow_vars(elem, tval);
    set_container(tval, result);
    flow_vars(tval, get_element_avar(new_cs));
  }
  if (mix && new_cs->sym->element) {
    fill_tvals(es->fun, p, o + new_cs->vars.n);
    for (int i = 0; i < new_cs->vars.n; i++) {
      AVar *tval = make_AVar(p->tvals[o + i], es);
      flow_vars(new_cs->vars[i], tval);
      set_container(tval, result);
      flow_vars(tval, get_element_avar(new_cs));
    }
    fill_tvals(es->fun, p, o + cs->vars.n);
    for (int i = 0; i < cs->vars.n; i++) {
      AVar *tval = make_AVar(p->tvals[o + i], es);
      flow_vars(cs->vars[i], tval);
      set_container(tval, result);
      flow_vars(tval, get_element_avar(new_cs));
    }
  }
  // issues/220: an instance of a tuple subclass has positional elements
  // only; its class's `has` are the prototype's slots.
  int nhas = is_tuple_instance_cs(cs) ? 0 : cs->sym->has.n;
  fill_tvals(es->fun, p, o + nhas);
  for (int i = 0; i < nhas; i++) {
    Sym *h = cs->sym->has[i];
    AVar *iv = unique_AVar(h->var, cs);
    AVar *tval = make_AVar(p->tvals[o + i], es);
    flow_vars(iv, tval);
    set_container(tval, result);
    AVar *niv = unique_AVar(h->var, new_cs);
    // issue 078 (Option D): skip crediting `niv` with this field's
    // clone-time copy when elide_source (the clone's literal source
    // operand Sym, e.g. a class's own prototype) says its class's
    // OWN __init__ unconditionally overwrites this field before any
    // instance built this way is observable. Purely a type-precision
    // decision -- doesn't change what runtime code clone() emits
    // (cg.cc's P_prim_clone is a single whole-struct
    // _CG_prim_clone_dst call, not per-field, so the real value is
    // still physically copied at runtime regardless).
    if (!elide_source || !elide_source->clone_elides_fields.n ||
        !elide_source->clone_elides_fields.in(if1_cannonicalize_string(if1, h->name)))
      flow_vars(tval, niv);
    if (mix) flow_vars(tval, get_element_avar(new_cs));
  }
  for (int i = nhas; i < cs->vars.n; i++) {
    fill_tvals(es->fun, p, o + cs->vars.n);
    AVar *tval = make_AVar(p->tvals[o + i], es);
    flow_vars(cs->vars[i], tval);
    set_container(tval, result);
    if (!merge) {
      new_cs->vars.fill(cs->vars.n);
      if (!new_cs->vars[i]) new_cs->vars[i] = unique_AVar(cs->vars[i]->var, new_cs);
      flow_vars(tval, new_cs->vars[i]);
    } else
      flow_vars(tval, get_element_avar(new_cs));
  }
}



static bool nil_member_is_representable(AVar *arg, AType *diff, AType *legal) {
  if (!nilarg_enabled()) return false;
  for (CreationSet *c : diff->sorted)  // the rejected part must be nil, and nothing else
    if (!c || !c->sym || c->sym->type != sym_nil_type) return false;
  AType *t = arg->out->type;
  if (!t) return false;
  // Ask the representation question directly: is this a nullable POINTER?
  // That used to be read off the projection -- "canonicalization stripped
  // the nil" -- which is true exactly when no num_kind scalar is present
  // (issue 060). It is the same rule, but stated so it does not depend on
  // whether `->type` carries nil (ifa/178's keep-nil experiment does).
  // {None, scalar} stays an error (issue 060), and so does a pure `None`.
  if (!atype_repr(t).nullable_pointer()) return false;
  Vec<CreationSet *> pointee;
  for (CreationSet *c : t->sorted)
    if (c && c->sym && c->sym->type != sym_nil_type) pointee.add(c);
  return type_diff(make_AType(pointee), legal) == fa->type_world.bottom_type;  // ... and the pointee is legal
}

// for send nodes, add call edges and more complex constraints
// which depend on the computed types (compare to add_send_constraints)
static void add_send_edges_pnode(PNode *p, EntrySet *es) {
  if (!p->prim) {
    assert(p->lvals.n == 1);
    AVar *result = make_AVar(p->lvals[0], es);
    Vec<AVar *> args;
    for (int i = p->rvals.n - 1; i > 0; i--) {
      AVar *av = make_AVar(p->rvals[i], es);
      av->arg_of_send.add(result);
      args.add(av);
    }
    AVar *a0 = make_AVar(p->rvals[0], es);
    if (all_applications(p, es, a0, args, p->code->names, 0, (Partial_kind)p->code->partial) > 0) make_closure(result);
  } else {
    // argument and return constraints
    int n = p->prim->nargs < 0 ? -p->prim->nargs : p->prim->nargs;
    AVar *a = nullptr, *b = nullptr;
    int iarg = 0;
    for (int i = 1; i < p->rvals.n; i++) {
      if (i - 1 == p->prim->pos) continue;
      AVar *arg = make_AVar(p->rvals[i], es);
      // record violations
      AType *argdiff = type_diff(arg->out, p->prim->args[iarg]);
      if (argdiff != fa->type_world.bottom_type &&
          !nil_member_is_representable(arg, argdiff, p->prim->args[iarg]))  // ifa/164
        // A `reply` has no result: `return NotImplemented` (issues/228).
        type_violation(ATypeViolation_kind::PRIMITIVE_ARGUMENT, arg, argdiff,
                       p->lvals.n ? make_AVar(p->lvals[0], es) : nullptr);
      switch (p->prim->arg_types[iarg]) {
        default:
          break;
        case PRIM_TYPE_ANY_NUM_A:
          a = arg;
          break;
        case PRIM_TYPE_ANY_NUM_B:
          b = arg;
          break;
        case PRIM_TYPE_ANY_INT_A:
          a = arg;
          break;
        case PRIM_TYPE_ANY_INT_B:
          b = arg;
          break;
      }
      if (i - 1 < n - 1) iarg++;
    }
    if (p->prim->index == P_prim_primitive) {
      RegisteredPrim *rp = prim_get(p->rvals[1]->sym->name);
      if (rp && rp->check_fn) rp->check_fn(p, es);
    }
    for (int i = 0; i < p->lvals.n; i++) {
      // connect the flows, but prevent values from passing
      // so that splitting can attribute causality
      if ((p->prim->ret_types[i] == PRIM_TYPE_ANY_NUM_AB || p->prim->ret_types[i] == PRIM_TYPE_ANY_NUM_A ||
           p->prim->ret_types[i] == PRIM_TYPE_ANY_INT_A || p->prim->ret_types[i] == PRIM_TYPE_BOOL) &&
          n == 3) {
        AVar *res = make_AVar(p->lvals[i], es);
        fill_tvals(es->fun, p, p->lvals.n);
        AVar *t = make_AVar(p->tvals[i], es);
        flow_var_type_permit(t, fa->type_world.bottom_type);
        flow_vars(a, t);
        flow_vars(b, t);
        flow_vars(t, res);
        // can we fold this?
        static int dbgfold = -1;
        if (dbgfold < 0) dbgfold = getenv("PYC_DBG_FOLD") ? 1 : 0;
        if (dbgfold && a->out && b->out && a->out->n && b->out->n &&
            (a->out->n != 1 || b->out->n != 1 || !a->out->v[0]->sym->imm.const_kind ||
             !b->out->v[0]->sym->imm.const_kind)) {
          cchar *why = (a->out->n != 1 || b->out->n != 1)
                           ? "operand holds >1 CreationSet"
                           : "operand is not an immediate constant";
          fprintf(stderr, "[fold] NO prim=%s in %s: %s  a.n=%d[%s%s] b.n=%d[%s%s]\n",
                  p->prim->name ? p->prim->name : "?",
                  (es && es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", why, a->out->n,
                  a->out->n ? (a->out->v[0]->sym->name ? a->out->v[0]->sym->name : "?") : "",
                  (a->out->n == 1 && a->out->v[0]->sym->imm.const_kind) ? " const" : " abstract", b->out->n,
                  b->out->n ? (b->out->v[0]->sym->name ? b->out->v[0]->sym->name : "?") : "",
                  (b->out->n == 1 && b->out->v[0]->sym->imm.const_kind) ? " const" : " abstract");
        }
        if (a->out && b->out && a->out->n && b->out->n) {
          AType *nt = p->prim->ret_types[i] == PRIM_TYPE_BOOL ? fa->type_world.bool_type : type_num_fold(p->prim, a->out, b->out);
          if (a->out->n == 1 && b->out->n == 1 && a->out->v[0]->sym->imm.const_kind &&
              b->out->v[0]->sym->imm.const_kind) {
            Immediate imm;
            // ifa/issues/081: nt can be an empty AType here -- e.g. one
            // operand's type falls outside fa->type_world.anynum_kind
            // (a bool operand, unless the frontend opted bool into the
            // numeric lattice via IFACallbacks::bool_is_numeric) -- in
            // which case nt->v[0] would index off the end of an empty
            // Vec. Salvage the same way the other "can't fully fold"
            // cases in this function already do, rather than crash.
            if (!nt->n)
              update_in(res, nt);
            else if (!fold_constant(p->prim->index, &a->out->v[0]->sym->imm, &b->out->v[0]->sym->imm, &imm))
              update_in(res, make_constant(imm, nt->v[0]->sym));
            else
              update_in(res, nt);
          } else
            update_in(res, nt);
        }
      } else if ((p->prim->ret_types[i] == PRIM_TYPE_ANY_NUM_A || p->prim->ret_types[i] == PRIM_TYPE_ANY_INT_A ||
                  p->prim->ret_types[i] == PRIM_TYPE_BOOL) &&
                 n == 2) {
        AVar *res = make_AVar(p->lvals[i], es);
        fill_tvals(es->fun, p, p->lvals.n);
        AVar *t = make_AVar(p->tvals[i], es);
        flow_var_type_permit(t, fa->type_world.bottom_type);
        flow_vars(a, t);
        flow_vars(t, res);
        if (a->out && a->out->n) {
          AType *nt = p->prim->ret_types[i] == PRIM_TYPE_BOOL ? fa->type_world.bool_type : type_num_fold(p->prim, a->out, a->out);
          if (a->out->n == 1 && a->out->v[0]->sym->imm.const_kind) {
            Immediate imm;
            // ifa/issues/081: see the binary-op case above -- nt can be
            // empty here too (e.g. an un-opted-in bool operand).
            if (!nt->n)
              update_in(res, nt);
            else if (!fold_constant(p->prim->index, &a->out->v[0]->sym->imm, 0, &imm))
              update_in(res, make_constant(imm, nt->v[0]->sym));
            else
              update_in(res, nt);
          } else
            update_in(res, nt);
        }
      }
    }
    AVar *result = p->lvals.n ? make_AVar(p->lvals[0], es) : 0;
    // CONTRACT (survey S2): every snapshot-style transfer below
    // (isinstance, len, merge, index_object, destruct, period,
    // ... -- anything iterating an operand's ->out->sorted at
    // execution time) relies on THIS blanket registration to be
    // re-run when operand types arrive later. It hangs off the
    // result AVar, so a prim SEND without lvals has no resume
    // path -- such prims must not read operand->out in their
    // transfer (today only reply-shaped prims are lval-less).
    if (result)
      for (int i = 0; i < p->rvals.n; i++) make_AVar(p->rvals[i], es)->arg_of_send.add(result);
    int o = p->rvals.v[0]->sym == sym_primitive ? 2 : 1;
    // specifics
    add_prim_send_constraints(p, es, result, o);
  }
}

// Walk back from a Var's def through the wrapper shapes
// pyc emits, returning the originating discriminator PNode.
// Returns v->def if no recognized wrapper is found.
//
// Shapes peeled:
//   - pure MOVE chains
//   - the SEND3 (invocation) → SEND2 (period-bind) → SEND1
//     chain that the frontend emits around every `if cond:`
//     via the __pyc_to_bool__ method dispatch.
//     SEND3 has 1 rval (the bound method); SEND2 has 4
//     rvals: [sym_operator, recv, sym_period, method_sym].
//
// Walk a single-predecessor CFG chain from `from` looking for the
// Code_IF PNode that gates it (issue 059). Bounded the same way
// peel_wrapper_def itself is -- a branch is typically just a label
// (the jump target) then the write itself, but this doesn't assume
// an exact hop count.
static PNode *find_gating_if(PNode *from, int max_depth) {
  PNode *w = from;
  for (int hop = 0; hop < max_depth && w; hop++) {
    if (w->code && w->code->kind == Code_IF && w->rvals.n) return w;
    if (w->cfg_pred.n != 1) return nullptr;
    w = w->cfg_pred[0];
  }
  return nullptr;
}

// Issue 059: does `p` (a PNode with phi children -- i.e. a CFG merge
// point) have a phi entry for `cur` that matches pyc's `guarded_bool`
// helper's exact shape (python_ifa_build_if1.cc)? `guarded_bool`
// collapses an arbitrary discriminator check into a plain boolean by
// merging two branches: the else branch UNCONDITIONALLY writes the
// literal constant `sym_false`; the then branch writes whatever
// `build_then` returned.
//
// Soundness requires BOTH branches to be the literal constants
// `sym_true`/`sym_false`, not just the else branch being `sym_false`.
// If `build_then` returns something else -- a guard's result
// (`case None if cond:`), or a real AND-fold of sub-pattern matches
// (`case Point(x=0, y=0):`, `case [a, b]:`) -- then `result == true`
// still implies the discriminator was true (an AND can only be true
// if every operand, including the discriminator, was true), but
// `result == false` does NOT imply the discriminator was false: it
// could equally mean the discriminator was true but the guard/
// sub-pattern failed. Narrowing the false-branch view in that case
// would be UNSOUND (confirmed empirically: it produced a wrong
// captured value, not just a missed optimization, when guard-gated).
// `combine_bool`'s own short-circuit (`a == sym_true` returns `b`
// unchanged) means a pattern kind with no discriminating sub-pattern
// at all (e.g. every attribute/element itself a bare capture) DOES
// collapse `build_then`'s result to literal `sym_true` naturally --
// so this restriction excludes exactly the unsound cases without
// needing to special-case which pattern kind produced them.
//
// If found, returns the enclosing if1_if's own condition Var -- the
// real discriminator `guarded_bool` wrapped -- so the caller can
// continue peeling into it (composes with nested guarded_bool calls).
static Var *peel_guarded_bool_merge(PNode *p, Var *cur, int max_depth) {
  for (PNode *ph : p->phi) {
    if (ph->lvals.n != 1 || ph->lvals[0] != cur || ph->rvals.n != 2) continue;
    PNode *common_if = nullptr;
    bool saw_true = false, saw_false = false;
    for (Var *branch_val : ph->rvals) {
      PNode *w = branch_val->def;
      if (!w || !w->code || w->code->kind != Code_MOVE || w->rvals.n != 1) return nullptr;
      Sym *src_sym = w->rvals[0]->sym;
      if (src_sym == sym_true) saw_true = true;
      else if (src_sym == sym_false) saw_false = true;
      else return nullptr;
      PNode *gating_if = find_gating_if(w, max_depth);
      if (!gating_if) return nullptr;
      if (!common_if) common_if = gating_if;
      else if (common_if != gating_if) return nullptr;
    }
    return (saw_true && saw_false && common_if) ? common_if->rvals.v[0] : nullptr;
  }
  return nullptr;
}

// Used by issue-025 narrowing recognition to look through
// the wrapper for `is None`, `is not None`, isinstance, etc.
// Depth-bounded as a safety net; see ifa/analysis/NOTES.md.
//
// issues/185: `*negated` is set when an odd number of the peeled calls
// invert the truth (`not x`). This used to peel through EVERY zero-argument
// method call, so `if not isinstance(l, list): return False` narrowed as
// `if isinstance(l, list)`: the code after it saw l's non-list members,
// none for a list caller, and `l` had no type. It also peeled through
// `it.__next__()` as if the result were `it`. Only a call the frontend
// names a truth wrapper (narrowing_wrapper_polarity) is peeled now.
static void narrow_repeated_reads(PNode *ifp, EntrySet *es, Var *operand, int side, AVarRestrictPred pred, Sym *cls,
                                  AType *type, AType *classes = nullptr);  // issues/196
static Var *value_root(Var *v);

// pyc issues/226: the value `v` is, back through moves, phy splits, and a
// phi that merges copies of ONE value (a variable live across an if/else is
// split and re-merged in SSU form though it never changes).
static Var *value_root_through_merges(Var *v) {
  for (int hops = 0; v && hops < 64; hops++) {
    Var *r = value_root(v);
    if (!r || !r->def) return r;
    Var *common = nullptr;
    bool one = false;
    for (PNode *ph : r->def->phi) {
      if (ph->lvals.n != 1 || ph->lvals[0] != r || !ph->rvals.n) continue;
      one = true;
      for (Var *x : ph->rvals) {
        Var *xr = value_root(x);
        if (!xr || (common && xr != common)) { one = false; break; }
        common = xr;
      }
    }
    if (!one || !common || common == r) return r;
    v = common;
  }
  return v;
}

// pyc issues/226: is `v` a disjunction of isinstance tests on one operand?
// `isinstance(x, (A, B))` is lowered to `t0 = isinstance(x, A); t1 =
// isinstance(x, B); r = t0 if t0 else t1` (python_ifa_build_if1.cc), so the
// condition an `if` tests is a phi of the tests' values. Collects each
// leaf's class value and the operand. A true result implies some leaf was
// true whatever the merge's shape; *exact says a false one implies every
// leaf was false, which holds when each merge is `c if c else rest` (the
// merge's own condition is the value of its true side).
static bool isinstance_disjunction(Var *v, Var **operand, Vec<Var *> &class_vars, bool *exact, int depth = 0) {
  if (depth > 32) return false;
  Var *r = value_root(v);
  if (!r || !r->def) return false;
  PNode *d = r->def;
  if (d->prim && d->prim->index == P_prim_isinstance && d->rvals.n >= 2 && d->lvals.n && d->lvals[0] == r) {
    Var *o = value_root_through_merges(d->rvals[d->rvals.n - 2]);
    if (!o || (*operand && *operand != o)) return false;
    *operand = o;
    class_vars.add(d->rvals[d->rvals.n - 1]);
    return true;
  }
  for (PNode *ph : d->phi) {
    if (ph->lvals.n != 1 || ph->lvals[0] != r || ph->rvals.n < 2) continue;
    // The merge's gating IF and whether its condition is one of the sides.
    PNode *gate = nullptr;
    bool cond_is_side = false;
    for (Var *x : ph->rvals) {
      PNode *w = x ? x->def : nullptr;
      PNode *g = w ? find_gating_if(w, 8) : nullptr;
      if (!g || (gate && g != gate)) { gate = nullptr; break; }
      gate = g;
    }
    if (gate && gate->rvals.n) {
      Var *c = value_root(gate->rvals[0]);
      for (Var *x : ph->rvals)
        if (value_root(x) == c) cond_is_side = true;
    }
    if (!cond_is_side) *exact = false;
    for (Var *x : ph->rvals)
      if (!isinstance_disjunction(x, operand, class_vars, exact, depth + 1)) return false;
    return true;
  }
  return false;
}

static PNode *peel_wrapper_def(Var *v, bool *negated, int max_depth = 6, Var **peeled = nullptr) {
  *negated = false;
  if (peeled) *peeled = v;
  if (!v || !v->def) return v ? v->def : nullptr;
  Var *cur = v;
  PNode *p = v->def;
  for (int hop = 0; hop < max_depth && p && p->code; hop++) {
    bool advanced = false;
    if (p->code->kind == Code_MOVE && p->rvals.n == 1) {
      Var *src = p->rvals[0];
      if (src && src->def && src->def != p) {
        cur = src;
        p = src->def;
        advanced = true;
      }
    }
    if (!advanced && p->code->kind == Code_SEND && p->rvals.n == 1) {
      Var *bound = p->rvals[0];
      if (bound && bound->def && bound->def != p &&
          bound->def->code && bound->def->code->kind == Code_SEND &&
          bound->def->rvals.n == 4) {
        PNode *bind = bound->def;
        Var *recv = bind->rvals[1];
        int polarity = if1->callback->narrowing_wrapper_polarity(bind->rvals[3] ? bind->rvals[3]->sym : nullptr);
        if (polarity && recv && recv->def && recv->def != bind) {
          if (polarity < 0) *negated = !*negated;
          cur = recv;
          p = recv->def;
          advanced = true;
        }
      }
    }
    // The selector-first form of the same wrapper, `SEND(__not__, x)`:
    // how pyc lowers `x is not None` (`not isinstance(x, NoneType)`).
    // Only the bound-method form above was peeled, so `is not None`
    // narrowed nothing; that went unseen while a {None, T*} needed no
    // narrowing to be represented (issues/048).
    if (!advanced && p->code->kind == Code_SEND && p->rvals.n == 2 && p->rvals[0] &&
        p->rvals[0]->sym && p->rvals[0]->sym->is_symbol) {
      int polarity = if1->callback->narrowing_wrapper_polarity(p->rvals[0]->sym);
      Var *recv = p->rvals[1];
      if (polarity && recv && recv->def && recv->def != p) {
        if (polarity < 0) *negated = !*negated;
        cur = recv;
        p = recv->def;
        advanced = true;
      }
    }
    // issue 059: peel through a guarded_bool-style boolean collapse
    // -- a phi-merge (at the CFG join point after an if/else) with
    // exactly two sources, one of which unconditionally writes
    // `sym_false`. See peel_guarded_bool_merge's own comment.
    if (!advanced && p->phi.n) {
      Var *discriminator = peel_guarded_bool_merge(p, cur, max_depth);
      if (discriminator && discriminator->def && discriminator->def != p) {
        cur = discriminator;
        p = discriminator->def;
        advanced = true;
      }
    }
    if (!advanced) break;
  }
  if (peeled) *peeled = cur;
  return p;
}

// ifa/178: does this contour RETURN -- reach its exit (pyc: the `reply`)
// along a normal path? Since ifa/049 a raise does not count: the walk does
// not follow an `exc_exit` goto (add_pnode_constraints), so a contour that
// does not return can only raise, fault, or never terminate.
static bool es_reaches_exit(EntrySet *es) { return !es->fun->exit || es->returns; }

// ifa/049: can `f` return normally in any of its contours? False for a
// function that can only raise (or never terminates). Post-FA consumers
// (the inliner) ask this rather than whether the reply is live: DCE kills
// the reply of any function whose result is unused.
bool fun_can_return(Fun *f) {
  if (!f || !f->exit || f->sym->is_generator || f->sym->is_async || !f->ess.n) return true;
  for (EntrySet *es : f->ess)
    if (es && es->returns) return true;
  return false;
}

// ifa/049: does call `p` never return normally -- it dispatched, and none
// of its callee contours reaches its exit? (gate_send's question.)
static bool call_never_returns(PNode *p, EntrySet *es) {
  Vec<AEdge *> *m = es->out_edge_map.get(p);
  if (!m) return false;
  bool any = false;
  for (AEdge *e : *m) {
    if (!e || !es->out_edges.set_in(e) || !e->to) continue;
    Sym *f = e->to->fun->sym;
    if (f->is_generator || f->is_async || es_reaches_exit(e->to)) return false;
    any = true;
  }
  return any;
}

// ifa/049: the call whose pending exception `if_p` (an `exc_check` IF)
// tests. The frontend emits `t = <exception slot>; c = isinstance(t,
// None); if c` directly after the call (emit_exc_check), so it is the
// MOVE's sole CFG predecessor, reached through the condition's defs.
static PNode *exc_check_call(PNode *if_p) {
  if (!if_p->code || !if_p->code->exc_check || !if_p->rvals.n) return nullptr;
  Var *cond = if_p->rvals[0];
  PNode *test = cond ? cond->def : nullptr;
  if (!test) return nullptr;
  for (Var *v : test->rvals) {
    PNode *mv = v ? v->def : nullptr;
    if (!mv || !mv->code || mv->code->kind != Code_MOVE || mv->cfg_pred.n != 1) continue;
    PNode *call = mv->cfg_pred[0];
    if (call && call->code && call->code->kind == Code_SEND && !call->prim) return call;
  }
  return nullptr;
}


// ifa/178: this contour has reached its exit, so a caller gated on it
// (gate_send) resumes past the call.
static void release_callers(EntrySet *es) {
  for (AEdge *ee : es->edges)
    if (ee && ee->from && ee->pnode && ee->pnode->lvals.n == 1) {
      AVar *r = make_AVar(ee->pnode->lvals[0], ee->from);
      if (r->gates_flow)
        release_gate(r);
    }
}

// ifa/178: is this receiver None and nothing else? Asked by gate_send
// mid-walk, and again by collect_member_violations on the converged types.
static bool receiver_is_only_nil(AVar *obj) {
  if (obj->out == fa->type_world.bottom_type) return false;
  for (CreationSet *cs : obj->out->sorted)
    if (!cs || !cs->sym || cs->sym->type != sym_nil_type) return false;
  return true;
}

// ifa/049: is call `p` followed by its pending-exception check?
static bool call_has_exc_check(PNode *p) {
  PNode *n = p;
  for (int i = 0; i < 4 && n && n->cfg_succ.n == 1; i++) {
    n = n->cfg_succ[0];
    if (n->code && n->code->kind == Code_IF) return exc_check_call(n) == p;
  }
  return false;
}

enum { GATE_NONE = 0, GATE_NORETURN, GATE_RAISES };

// ifa/178, 049: does send `p` complete in contour `es`? GATE_NORETURN: it
// cannot -- the code after it is unreachable and codegen traps. GATE_RAISES:
// it completes by raising, with no exception check after it (builtin-module
// code does not check), so the code after it is unreachable too, and the
// contour itself raises; codegen returns at once. A call that raises and
// IS checked is not gated: settle_gated_contours keeps the check's
// pending-exception branch, so a handler stays reachable.
static int send_gate_kind(PNode *p, EntrySet *es) {
  if (p->lvals.n != 1) return GATE_NONE;
  AVar *result = make_AVar(p->lvals[0], es);
  if (result->contour != es || result->out != fa->type_world.bottom_type) return GATE_NONE;
  if (p->prim) {
    if (p->prim->index != P_prim_period) return GATE_NONE;
    return receiver_is_only_nil(make_AVar(p->rvals[1], es)) ? GATE_NORETURN : GATE_NONE;
  }
  if (!call_never_returns(p, es)) return GATE_NONE;
  bool raises = false;
  for (AEdge *e : *es->out_edge_map.get(p))
    if (e && es->out_edges.set_in(e) && e->to && e->to->raises) raises = true;
  if (!raises) return GATE_NORETURN;
  return call_has_exc_check(p) ? GATE_NONE : GATE_RAISES;
}

// ifa/049: contour `es` can leave by raising; its callers' gates are
// re-asked, as when it first returns.
static void note_raises(EntrySet *es) {
  if (es->raises) return;
  es->raises = 1;
  release_callers(es);
}

// ifa/178: a send that cannot complete. The code after it is unreachable,
// not untyped -- the rule Code_IF applies to a bottom condition -- so the
// walk stops there and the send's result AVar holds the gate. Two cases,
// each decided by something whose growth lifts the gate:
//
// - An attribute read whose receiver is None and nothing else. That is
//   CPython's AttributeError (codegen emits the fault). Its result becomes
//   typed only if the receiver gains a class, which is flow from upstream,
//   never from the code the gate holds back.
// - A call that dispatched, none of whose callee contours reaches its
//   exit: the callee never returns, so neither does the call. Decided
//   from the CALLEE, not from the caller's result being bottom. A bottom
//   result with no edge is a failed dispatch, which is reported where it
//   happens; gating it would hold back the very flow that could resolve it
//   (`ac_encode`, `fysphun`: a loop-carried or later write widens the
//   operand). A callee reaching its exit re-walks its callers.
//   Generators and coroutines return a handle whatever the body does.
static bool gate_send(PNode *p, EntrySet *es) {
  int k = send_gate_kind(p, es);
  if (k == GATE_NONE) return false;
  AVar *result = make_AVar(p->lvals[0], es);
  result->gates_flow = 1;
  result->gate_raises = k == GATE_RAISES;
  if (k == GATE_RAISES) note_raises(es);
  return true;
}

static void add_pnode_constraints(PNode *p, EntrySet *es, Vec<PNode *> &done) {
  es->live_pnodes.set_add(p);
  if (p == es->fun->exit && !es->returns) {
    es->returns = 1;
    release_callers(es);
  }
  for (PNode *n : p->phi) {
    AVar *vv = make_AVar(n->lvals[0], es);
    for (Var *v : n->rvals) flow_vars(make_AVar(v, es), vv);
  }
  for (Var *v : p->rvals) make_AVar(v, es)->live_arg = 1;
  switch (p->code->kind) {
    default:
      break;
    case Code_GOTO:
      // ifa/049: the exceptional exit runs but produces no value. Its path
      // to the exit is live (codegen emits it; the function must return so
      // the caller sees the pending exception), but it is not WALKED: the
      // exit's `reply` reads the return value, and walking it would make
      // that read live in a contour that can only raise. Nor does it set
      // `returns`, so callers stop at their exception check (gate_send).
      if (p->code->exc_exit) {
        note_raises(es);
        for (PNode *n = p->cfg_succ.n == 1 ? p->cfg_succ[0] : nullptr; n;
             n = n->cfg_succ.n == 1 ? n->cfg_succ[0] : nullptr) {
          es->live_pnodes.set_add(n);
          if (n == es->fun->exit) break;
        }
        return;
      }
      break;
    case Code_SEND:
      add_send_constraints(p, es);
      add_send_edges_pnode(p, es);
      if (gate_send(p, es)) return;
      break;
    case Code_MOVE:
      for (int i = 0; i < p->rvals.n; i++) {
        AVar *lhs = make_AVar(p->lvals[i], es), *rhs = make_AVar(p->rvals.v[i], es);
        // ifa/issues/050 3b stage 1: first refusal on a load from a
        // mutable global cell. See IFACallbacks::provably_constant_load.
        // Skipping the flow below is the point, not a side effect: it is
        // what leaves the cell with no consumer, which is what makes a
        // write-only cell unobservable to the BOXING check.
        if (if1->callback) {
          // Flow from the store the load provably sees, not a snapshot of
          // its type (ifa/146 B): `update_gen(lhs, forced)` captured
          // whatever the store held when this MOVE was walked, and a store
          // fed by a call that returns its arms one at a time (`re.match`:
          // None first, then Match) left the load with the first arm only.
          AVar *src = nullptr;
          if (AType *forced = if1->callback->provably_constant_load(rhs, es, p, &src)) {
            if (src) {
              if (lhs->lvalue && src->lvalue)
                flow_vars(src, lhs);
              else
                flow_vars_assign(src, lhs);
            } else
              update_gen(lhs, forced);
            continue;
          }
        }
        if (lhs->lvalue && rhs->lvalue)
          flow_vars(rhs, lhs);
        else
          flow_vars_assign(rhs, lhs);
      }
      break;
    case Code_IF: {
      AVar *cond = make_AVar(p->rvals.v[0], es);
      AType *t = cond->out;
      if (t == fa->type_world.bottom_type) return;
      AType *b = type_intersection(t, fa->type_world.bool_type);
      AType *e = type_diff(t, b);
      if (e != fa->type_world.bottom_type) {
        AVar *if_send = new AVar(*cond);
        Var *vif = new Var(*cond->var);
        vif->def = p;
        if_send->var = vif;
        type_violation(ATypeViolation_kind::PRIMITIVE_ARGUMENT, cond, e, if_send);
      }
      // Note: previously this case `break`'d out (skipping
      // the per-branch blocks below) when `b == bool_type`
      // — i.e. cond was a polymorphic bool that could be
      // either True or False.  In that case the post-switch
      // default code merged both branches' phy lvals from
      // a single rval AVar, losing the per-branch SSU
      // distinction.  Issue 025 keeps the per-branch blocks
      // running for polymorphic conds so each branch's
      // SSU-renamed AVar gets its own narrowed-type flow,
      // enabling discriminator-based narrowing (isinstance,
      // is None) to take effect.

      // Issue 025: per-branch type narrowing.  When the
      // condition is the result of a recognized
      // discriminator primitive (today: prim_isinstance),
      // narrow the operand's per-branch SSU-renamed Var
      // (which the phy node below already creates as
      // lvals[0]=True, lvals[1]=False) by restricting it
      // to the matching/non-matching CreationSets.  The
      // restrict propagates via `out = in ∩ restrict`
      // (see update_in), so the narrowing flows through to
      // downstream uses in each branch without affecting
      // the other.
      // Issue 025: detect narrowing predicates that wrote
      // cond, and apply per-branch type filters to the SSU
      // per-branch Vars (which always exist — see the
      // ifa/tests/ir/ssu/14_isinstance_narrow.ir fixture).
      //
      // Two cases handled:
      //  (a) direct prim_isinstance call (rare — Python
      //      `isinstance` is a wrapper function),
      //  (b) call to the isinstance/is-None/is-not-None wrapper,
      //      recognized by callee sym name matching whatever
      //      IFACallbacks::narrowing_isinstance_name() /
      //      narrowing_is_none_name() / narrowing_is_not_none_name()
      //      (ifa.h) the frontend supplies -- nullptr (ifa's own
      //      default) means this frontend has none, so nothing here
      //      matches. ifa/issues/082.
      //
      // Status: the narrowing successfully targets the
      // per-branch SSU AVars (v_v1 / v_v2), but pyc's
      // strict no-boxing default emits BOXING violations
      // on the ORIGINAL Var (v) BEFORE these narrowed views
      // get a chance to gate downstream uses.  See issue
      // 025 for the deeper design constraint and follow-on
      // work needed (liveness-aware BOXING, or
      // SSU-rewrite-and-prune).
      Var *narrow_operand = nullptr;
      AType *narrow_true_type = nullptr;
      AType *narrow_false_type = nullptr;
      // Issue 026 Bug 5 fix: when narrowing can be
      // expressed as a type-level predicate (`is None`,
      // `is not None`, isinstance against a single class),
      // record it here so the lv view re-evaluates as new
      // CSs arrive at v->in.  Otherwise we fall back to
      // the snapshot-AType path (narrow_*_type above).
      AVarRestrictPred narrow_true_pred = RP_None;
      AVarRestrictPred narrow_false_pred = RP_None;
      Sym *narrow_pred_cls = nullptr;
      // Peel pyc's `if cond:` wrapper to find the
      // discriminator PNode.  Frontend lowers `if cond:` as:
      //   SEND1: t = cond_op(...)              ; the discriminator
      //   SEND2: m = operator cond_op . __pyc_to_bool__
      //   SEND3: bool_cond = m()
      //   IF bool_cond
      // peel_wrapper_def follows that chain (plus MOVE chains).
      //
      // The whole discriminator-recognition + narrowing
      // setup below is gated on `ifa_narrow` so we can
      // measure FA precision with/without narrowing in
      // isolation.  When disabled, narrow_operand stays
      // nullptr and the apply sites below fall through to
      // the unnarrowed flow_vars.
      bool negated = false;
      Var *peeled_cond = nullptr;
      PNode *iso_def = ifa_narrow ? peel_wrapper_def(p->rvals.v[0], &negated, 6, &peeled_cond) : nullptr;
      // pyc issues/226: `isinstance(x, (A, B))`, a disjunction of tests.
      AType *narrow_classes = nullptr;
      bool narrow_any_exact = true;
      bool side_waits = false;  // the operand is this contour's: see skip_true
      Var *any_operand = nullptr;
      Var *operand_var = nullptr;
      Var *type_var = nullptr;
      bool is_none_check = false;   // narrowing target: nil_type
      bool is_not_none_check = false;
      Sym *has_attr_sel = nullptr;  // issues/219: `has_attr(x, sel)`
      if (iso_def) {
        if (iso_def->prim && iso_def->prim->index == P_prim_has_attr && iso_def->rvals.n >= 4) {
          // The selector, when it names one member in this contour (a
          // literal, or a computed name the analysis knows); else no
          // narrowing, as isinstance with an unknown class.
          AVar *sav = make_AVar(iso_def->rvals[3], es);
          if (sav->out && sav->out->sorted.n == 1 && selector_cs_name(sav->out->sorted[0])) {
            operand_var = iso_def->rvals[2];
            has_attr_sel = sav->out->sorted[0]->sym;
          }
        } else if (iso_def->prim &&
            iso_def->prim->index == P_prim_isinstance) {
          int n = iso_def->rvals.n;
          if (n >= 2) {
            operand_var = iso_def->rvals[n - 2];
            type_var = iso_def->rvals[n - 1];
          }
        } else if (iso_def->code &&
                   iso_def->code->kind == Code_SEND &&
                   iso_def->rvals.n >= 3) {
          // SEND layout:
          //   rvals[0] = function ref
          //   rvals[1..] = args
          // Recognized patterns:
          //   - Python `isinstance(obj, ci)` wrapper.
          //   - `x is None` / `x is not None` via the
          //     __is__ / __nis__ method dispatch (issue 004
          //     partial fix).  For these, one of the two
          //     operands is the None constant.
          Var *fn_var = iso_def->rvals[0];
          cchar *fname = (fn_var && fn_var->sym && fn_var->sym->name)
                             ? fn_var->sym->name : nullptr;
          // ifa/issues/082: the specific names recognized here are a
          // frontend policy (IFACallbacks::narrowing_isinstance_name /
          // narrowing_is_none_name / narrowing_is_not_none_name,
          // ifa.h), not baked into ifa's own generic FA -- a frontend
          // that doesn't override them (nullptr default) gets none of
          // this narrowing, so an unrelated same-named function is
          // never misinterpreted.
          cchar *isinstance_name = if1->callback->narrowing_isinstance_name();
          cchar *is_none_name = if1->callback->narrowing_is_none_name();
          cchar *is_not_none_name = if1->callback->narrowing_is_not_none_name();
          if (fname && isinstance_name && !strcmp(fname, isinstance_name) &&
              iso_def->rvals.n >= 3) {
            operand_var = iso_def->rvals[1];
            type_var = iso_def->rvals[2];
          } else if (fname &&
                     ((is_none_name && !strcmp(fname, is_none_name)) ||
                      (is_not_none_name && !strcmp(fname, is_not_none_name))) &&
                     iso_def->rvals.n >= 3) {
            // rvals[1] = self, rvals[2] = x.  Narrow whichever
            // operand isn't the None constant.  If both or
            // neither, skip.
            Var *self_v = iso_def->rvals[1];
            Var *x_v = iso_def->rvals[2];
            AVar *self_av = make_AVar(self_v, es);
            AVar *x_av = make_AVar(x_v, es);
            // The None operand is the one that is ONLY None. Asking whether
            // an operand MAY be None made `v is not None` with v {None, int}
            // look like two None operands, and nothing was narrowed
            // (issues/048).
            auto only_none = [](AVar *av) {
              if (!av->out->sorted.n) return false;
              for (CreationSet *cs : av->out->sorted)
                if (cs->sym->type != sym_nil_type) return false;
              return true;
            };
            bool self_is_none = only_none(self_av), x_is_none = only_none(x_av);
            // Find the non-None operand for narrowing.
            if (self_is_none && !x_is_none) {
              operand_var = x_v;
            } else if (x_is_none && !self_is_none) {
              operand_var = self_v;
            }
            if (operand_var) {
              if (is_none_name && !strcmp(fname, is_none_name)) is_none_check = true;
              else is_not_none_check = true;
            }
          }
        }
      }
      if (iso_def && !operand_var && iso_def->phi.n && peeled_cond) {
        Vec<Var *> class_vars;
        if (isinstance_disjunction(peeled_cond, &any_operand, class_vars, &narrow_any_exact) && any_operand &&
            class_vars.n >= 2) {
          AType *cls = fa->type_world.bottom_type;
          bool known = true;
          for (Var *cv : class_vars) {
            AVar *ca = make_AVar(cv, es);
            if (!ca->out || !ca->out->sorted.n) { known = false; break; }
            for (CreationSet *c2 : ca->out->sorted)
              if (!c2 || !c2->sym || !c2->sym->meta_type) known = false;
            cls = type_union(cls, ca->out);
          }
          if (known) {
            narrow_classes = cls;
            operand_var = any_operand;
          }
        }
      }
      // A frontend's own test (IFACallbacks::narrowing_test).
      Sym *frontend_arg = nullptr;
      if (iso_def && !operand_var) {
        if (Var *ov = if1->callback->narrowing_test(iso_def, &frontend_arg))
          operand_var = ov;
        else
          frontend_arg = nullptr;
      }
      if (operand_var) {
        AVar *operand_av = make_AVar(operand_var, es);
        AType *tt = fa->type_world.bottom_type;
        AType *ft = fa->type_world.bottom_type;
        if (narrow_classes) {
          side_waits = operand_av->contour == (void *)es;  // else its next type resumes nothing here
          operand_av->gates_narrowed_if = 1;
          Vec<PNode *> *gp = narrowed_if_gates.get(operand_av);
          if (!gp) narrowed_if_gates.put(operand_av, (gp = new Vec<PNode *>));
          if (!gp->in(p)) gp->add(p);
          narrow_true_pred = RP_IsInstanceOfAny;
          narrow_false_pred = narrow_any_exact ? RP_NotInstanceOfAny : RP_None;
          for (CreationSet *cs1 : operand_av->out->sorted) {
            bool any = false;
            for (CreationSet *c2 : narrow_classes->sorted)
              if (c2->sym->meta_type->implementors.in(cs1->sym->type)) any = true;
            if (any) tt = type_union(tt, make_AType(cs1));
            else if (narrow_any_exact) ft = type_union(ft, make_AType(cs1));
          }
        } else if (has_attr_sel) {
          // issues/219: the true branch keeps the receivers that may have
          // the attribute, the false branch those that may lack it (a
          // field the class may leave unset is in both).
          narrow_pred_cls = has_attr_sel;
          narrow_true_pred = RP_MayHaveMember;
          narrow_false_pred = RP_MayLackMember;
          cchar *nm = has_attr_sel->name;
          for (CreationSet *cs1 : operand_av->out->sorted) {
            int m = cs_has_member(cs1, nm);
            if (m != CS_MEMBER_NO) tt = type_union(tt, make_AType(cs1));
            if (m != CS_MEMBER_YES) ft = type_union(ft, make_AType(cs1));
          }
        } else if (type_var) {
          // isinstance path: True if operand's type implements
          // type_var's instance-class.
          AVar *type_av = make_AVar(type_var, es);
          // If type_av resolves to a single class, install a
          // predicate so late-arriving operand CSs get
          // re-classified.  (Issue 026 Bug 5.)
          if (type_av->out && type_av->out->sorted.n == 1) {
            CreationSet *cs2 = type_av->out->sorted[0];
            if (cs2 && cs2->sym && cs2->sym->meta_type) {
              narrow_pred_cls = cs2->sym;
              narrow_true_pred = RP_IsInstanceOf;
              narrow_false_pred = RP_NotInstanceOf;
            }
          }
          for (CreationSet *cs1 : operand_av->out->sorted) {
            bool matches = false;
            for (CreationSet *cs2 : type_av->out->sorted) {
              if (cs2->sym->meta_type &&
                  cs2->sym->meta_type->implementors.in(cs1->sym->type)) {
                matches = true;
                break;
              }
            }
            if (matches) tt = type_union(tt, make_AType(cs1));
            else ft = type_union(ft, make_AType(cs1));
          }
        } else if (frontend_arg) {
          narrow_pred_cls = frontend_arg;
          narrow_true_pred = RP_FrontendTest;
          narrow_false_pred = RP_NotFrontendTest;
          for (CreationSet *cs1 : operand_av->out->sorted) {
            if (if1->callback->narrowing_test_holds(frontend_arg, cs1))
              tt = type_union(tt, make_AType(cs1));
            else
              ft = type_union(ft, make_AType(cs1));
          }
        } else if (is_none_check || is_not_none_check) {
          // `x is None` / `x is not None`: True for None CSes,
          // False for everything else.  For __nis__, swap the
          // True / False partitions.  Both forms are
          // expressible as type-level predicates, so install
          // them — late-arriving CSs at operand_av->in get
          // classified correctly without re-running this
          // constraint setup.
          narrow_true_pred  = is_none_check ? RP_IsNilType    : RP_IsNotNilType;
          narrow_false_pred = is_none_check ? RP_IsNotNilType : RP_IsNilType;
          for (CreationSet *cs1 : operand_av->out->sorted) {
            bool is_none = (cs1->sym->type == sym_nil_type);
            if (is_none_check ? is_none : !is_none)
              tt = type_union(tt, make_AType(cs1));
            else
              ft = type_union(ft, make_AType(cs1));
          }
        }
        // issues/185: under `not`, the IF's true branch is the test's false.
        if (negated) {
          AType *t = tt;
          tt = ft;
          ft = t;
          AVarRestrictPred tp = narrow_true_pred;
          narrow_true_pred = narrow_false_pred;
          narrow_false_pred = tp;
        }
        if (tt != fa->type_world.bottom_type ||
            ft != fa->type_world.bottom_type ||
            narrow_true_pred != RP_None || narrow_false_pred != RP_None) {
          narrow_operand = operand_var;
          narrow_true_type = tt;
          narrow_false_type = ft;
        }
      }

      // pyc issues/226: an exact isinstance disjunction decides a side the
      // condition's bool cannot: one with nothing on it is not walked (yet;
      // the operand's next type resumes this IF). `if not isinstance(node,
      // (A, B)): raise` with only A and B reaching it never raises.
      bool skip_true =
          side_waits && narrow_true_pred != RP_None && narrow_true_type == fa->type_world.bottom_type;
      bool skip_false =
          side_waits && narrow_false_pred != RP_None && narrow_false_type == fa->type_world.bottom_type;
      if (!skip_true && type_intersection(b, fa->type_world.true_type) != fa->type_world.bottom_type) {
        for (PNode *n : p->phy) {
          AVar *vv = make_AVar(n->rvals[0], es);
          AVar *lv = make_AVar(n->lvals.v[0], es);
          flow_vars(vv, lv);
          if (narrow_operand && (n->rvals[0] == narrow_operand ||
                                 (narrow_classes && value_root_through_merges(n->rvals[0]) == narrow_operand))) {
            if (narrow_true_pred != RP_None)
              flow_var_permit_pred(lv, narrow_true_pred, narrow_pred_cls, narrow_classes);
            else if (narrow_true_type && narrow_true_type != fa->type_world.bottom_type)
              flow_var_type_permit(lv, narrow_true_type);
          }
        }
        if (narrow_operand)
          narrow_repeated_reads(p, es, narrow_operand, 0, narrow_true_pred, narrow_pred_cls, narrow_true_type, narrow_classes);
        PNode *n = p->cfg_succ[0];
        if (done.set_add(n)) add_pnode_constraints(n, es, done);
      }
      if (!skip_false && type_intersection(b, fa->type_world.false_type) != fa->type_world.bottom_type) {
        for (PNode *n : p->phy) {
          AVar *vv = make_AVar(n->rvals[0], es);
          AVar *lv = make_AVar(n->lvals.v[1], es);
          flow_vars(vv, lv);
          if (narrow_operand && (n->rvals[0] == narrow_operand ||
                                 (narrow_classes && value_root_through_merges(n->rvals[0]) == narrow_operand))) {
            if (narrow_false_pred != RP_None)
              flow_var_permit_pred(lv, narrow_false_pred, narrow_pred_cls, narrow_classes);
            else if (narrow_false_type && narrow_false_type != fa->type_world.bottom_type)
              flow_var_type_permit(lv, narrow_false_type);
          }
        }
        if (narrow_operand)
          narrow_repeated_reads(p, es, narrow_operand, 1, narrow_false_pred, narrow_pred_cls, narrow_false_type, narrow_classes);
        PNode *n = p->cfg_succ[1];
        if (done.set_add(n)) add_pnode_constraints(n, es, done);
      }
      return;
    }
  }
  for (PNode *n : p->phy) {
    AVar *vv = make_AVar(n->rvals[0], es);
    for (Var *v : n->lvals) flow_vars(vv, make_AVar(v, es));
  }
  for (PNode *n : p->cfg_succ) if (done.set_add(n)) add_pnode_constraints(n, es, done);
}

// issues/196: a narrowing reaches a REPEATED read. `x[2] if x[2] is not None
// else -1` tests one read of `x[2]` and uses another; the test narrows the
// first (the IF's phy split of its result), and the second was still
// {None, int}. When both are the same constant-key read -- `m = x.sel;
// r = m(k)` with one selector, one constant key and the same receiver, the
// second's reaching the IF's branch only through this IF's phy split -- and
// the receiver is a tuple, the second read IS the first value: a tuple is
// immutable and its `__getitem__` is the builtin's. "The same receiver" is
// one root value (value_root: back through moves and phy splits to a local's
// single definition or a formal), and the second read must be dominated by
// the IF's successor on the narrowed side. The second read's result then
// gets the same restriction.
//
// Whether the receiver is a tuple is a property of the converged types, so
// it is asked at quiescence (verify_repeated_reads, when no stage acted): a
// site whose receiver turns out to hold anything else is disabled for good
// and the analysis runs again. Disabling only ever grows, so this ends.
struct RepeatedRead {
  EntrySet *es;
  PNode *read;  // the second read's call
  Var *recv;    // its receiver
};
static Vec<RepeatedRead> repeated_reads;  // installed this pass
static std::unordered_set<PNode *> repeated_reads_disabled;

// `r = m(k)` with `m = recv.sel` and `k` a constant: the read's parts.
static bool constant_key_read(PNode *call, Var **recv, Sym **sel, Sym **key) {
  if (!call || !call->code || call->code->kind != Code_SEND || call->rvals.n != 2 || call->lvals.n != 1) return false;
  Var *m = call->rvals[0], *k = call->rvals[1];
  if (!m || !k || !k->sym || !k->sym->is_constant || !m->def) return false;
  PNode *b = m->def;
  if (!b->code || b->code->kind != Code_SEND || b->rvals.n != 4 || b->lvals.n != 1 || b->lvals[0] != m) return false;
  if (b->rvals[0]->sym != sym_operator || b->rvals[2]->sym != sym_period || !b->rvals[3]->sym->is_symbol) return false;
  *recv = b->rvals[1];
  *sel = b->rvals[3]->sym;
  *key = k->sym;
  return true;
}

// The value `v` is a copy of: back through moves and phy splits (a phy's
// copies are the value it splits). In SSU form the root has one definition.
// A load of a global, or of an outer function's variable, is its own root:
// the variable can be stored between two loads, so they are two values.
static Var *value_root(Var *v) {
  for (int hops = 0; v && hops < 256; hops++) {
    PNode *d = v->def;
    if (!d) return v;
    if (d->code && d->code->kind == Code_MOVE && d->rvals.n == 1 && d->lvals.n == 1 && d->lvals[0] == v) {
      Var *from = d->rvals[0];
      if (from->sym && v->sym && from->sym->nesting_depth != v->sym->nesting_depth) return v;
      v = from;
      continue;
    }
    PNode *src = nullptr;
    for (PNode *y : d->phy)
      for (Var *l : y->lvals)
        if (l == v) src = y;
    if (!src || !src->rvals.n) return v;
    v = src->rvals[0];
  }
  return nullptr;
}

// Is the root one value for the whole contour? A local's SSU definition is
// (one def), as is a formal; a global can be stored between two reads, and a
// local with no def that is not a formal is someone else's cell.
static bool single_value(Var *root, Fun *f) {
  if (!root || !root->sym || !root->sym->is_local) return false;
  if (root->def) return true;
  for (int i = 0; i < f->args.n; i++)
    if (f->args.v[i].key && f->args.v[i].value == root) return true;
  return false;
}

// Does every path from `f`'s entry to `q` pass through `s`?
static bool dominated_by(PNode *q, PNode *s, Fun *f) {
  if (q == s) return true;
  if (!f->entry || f->entry == s) return f->entry == s;
  Vec<PNode *> todo;
  std::unordered_set<PNode *> seen{f->entry, s};
  todo.add(f->entry);
  while (todo.n) {
    PNode *n = todo.pop();
    if (n == q) return false;
    for (PNode *m : n->cfg_succ)
      if (m && seen.insert(m).second) todo.add(m);
  }
  return true;
}

static bool tuple_only(AVar *av) {
  if (!av || !av->out || !av->out->sorted.n) return false;
  for (CreationSet *cs : av->out->sorted)
    if (!cs || !is_tuple_instance_cs(cs) || !(cs->sym == sym_tuple || cs->sym->type == sym_tuple ||
                                              sym_tuple->specializers.set_in(cs->sym)))
      return false;
  return true;
}

static void narrow_repeated_reads(PNode *ifp, EntrySet *es, Var *operand, int side, AVarRestrictPred pred, Sym *cls,
                                  AType *type, AType *classes) {
  if (pred == RP_None && (!type || type == fa->type_world.bottom_type)) return;
  Var *r = operand;
  while (r && r->def && r->def->code && r->def->code->kind == Code_MOVE && r->def->rvals.n == 1) r = r->def->rvals[0];
  Var *x;
  Sym *sel, *key;
  if (!r || !r->def || !constant_key_read(r->def, &x, &sel, &key)) return;
  Var *root = value_root(x);
  if (!single_value(root, es->fun)) return;
  for (PNode *q : es->fun->fa_send_PNodes) {
    if (q == r->def || repeated_reads_disabled.count(q)) continue;
    Var *x2;
    Sym *sel2, *key2;
    if (!constant_key_read(q, &x2, &sel2, &key2) || sel2 != sel || key2 != key) continue;
    if (!root || value_root(x2) != root) continue;
    if (side >= ifp->cfg_succ.n || !dominated_by(q, ifp->cfg_succ[side], es->fun)) continue;
    AVar *lv = make_AVar(q->lvals[0], es);
    if (pred != RP_None)
      flow_var_permit_pred(lv, pred, cls, classes);
    else
      flow_var_type_permit(lv, type);
    repeated_reads.add(RepeatedRead{es, q, x2});
  }
}

// At quiescence: every installed site whose receiver is not tuple-only is
// disabled. Returns whether any was, which asks for another pass.
static bool verify_repeated_reads() {
  bool bad = false;
  for (RepeatedRead &rr : repeated_reads)
    if (!tuple_only(make_AVar(rr.recv, rr.es)) && repeated_reads_disabled.insert(rr.read).second) bad = true;
  repeated_reads.clear();
  return bad;
}

// issues/175: the walk resumes where it was asked to, once the contour has
// been walked this pass. Walking the whole function again for every IF
// condition that grew cost hq2x ~580 walks of a 7400-node function per
// pass, and every operator's exception check made that function twice as
// large.
static void add_es_constraints(EntrySet *es) {
  if (!es->walked.n) {
    es->resume.clear();
    for (Var *v : es->fun->fa_Vars) add_var_constraint(make_AVar(v, es));
    es->walked.set_add(es->fun->entry);
    add_pnode_constraints(es->fun->entry, es, es->walked);
    return;
  }
  Vec<PNode *> r;
  r.move(es->resume);
  for (PNode *p : r)
    if (p) add_pnode_constraints(p, es, es->walked);
}

// issues/175: resume the walk of `es` at `p`, if the walk has passed it; a
// node not reached yet will be walked with whatever the types are then.
static void resume_walk(EntrySet *es, PNode *p) {
  if (!es->walked.n) {  // not walked this pass: the first walk does it all
    if (!es->in_es_worklist) {
      es->in_es_worklist = 1;
      fa->es_worklist.enqueue(es);
    }
    return;
  }
  if (!p || !es->walked.set_in(p)) return;
  es->resume.set_add(p);
  if (!es->in_es_worklist) {
    es->in_es_worklist = 1;
    fa->es_worklist.enqueue(es);
  }
}

// The IF nodes of `f` that test `v`. Vars belong to one Fun and do not
// change during analysis, so this is built once per Fun.
static Vec<PNode *> *ifs_testing(Fun *f, Var *v) {
  static Map<Fun *, Map<Var *, Vec<PNode *> *> *> by_fun;
  Map<Var *, Vec<PNode *> *> *m = by_fun.get(f);
  if (!m) {
    by_fun.put(f, (m = new Map<Var *, Vec<PNode *> *>));
    for (PNode *p : f->fa_if_PNodes) {
      if (!p || !p->rvals.n || !p->rvals[0]) continue;
      Vec<PNode *> *ps = m->get(p->rvals[0]);
      if (!ps) m->put(p->rvals[0], (ps = new Vec<PNode *>));
      ps->add(p);
    }
  }
  return m->get(v);
}

static inline bool is_fa_Var(Var *v) {
  return v->sym->type || v->sym->aspect || v->sym->is_constant || v->sym->is_symbol;
}

static void collect_Vars_PNodes(Fun *f) {
  f->fa_collected = 1;
  if (!f->entry) return;
  f->collect_Vars(f->fa_all_Vars, &f->fa_all_PNodes);
  qsort_by_id(f->fa_all_Vars);
  qsort_by_id(f->fa_all_PNodes);
  for (Var *v : f->fa_all_Vars) if (is_fa_Var(v)) f->fa_Vars.add(v);
  Primitives *prim = if1->primitives;
  for (PNode *p : f->fa_all_PNodes) {
    if (p->code->kind == Code_MOVE) f->fa_move_PNodes.add(p);
    if (p->code->kind == Code_IF) f->fa_if_PNodes.add(p);
    f->fa_phi_PNodes.append(p->phi);
    f->fa_phy_PNodes.append(p->phy);
    if (p->code->kind == Code_SEND) {
      p->prim = prim->find(p);
      f->fa_send_PNodes.add(p);
    }
  }
  for (Var *v : f->fa_all_Vars) if (v->sym->clone_for_constants) f->clone_for_constants = 1;
}

// Mid-FA inlining (FA::analyze) rewrites function bodies, and every list
// collect_Vars_PNodes built from the old body is then stale: the inlined
// copy's constants are missing from fa_Vars (so add_var_constraint never
// seeds them -- the failure 13888's comment describes for a hand-added
// constant), and its sends from fa_send_PNodes. Rebuild them for every
// Fun that had them.
static void recollect_Vars_PNodes() {
  for (Fun *f : fa->pdb->funs) {
    if (!f->fa_collected) continue;
    f->fa_Vars.clear();
    f->fa_all_Vars.clear();
    f->fa_all_PNodes.clear();
    f->fa_move_PNodes.clear();
    f->fa_if_PNodes.clear();
    f->fa_phi_PNodes.clear();
    f->fa_phy_PNodes.clear();
    f->fa_send_PNodes.clear();
    collect_Vars_PNodes(f);
  }
}

static AVar *get_filtered(AEdge *e, MPosition *p, AVar *av) {
  AVar *filtered = e->filtered_args.get(p);
  if (!filtered) {
    Var *filtered_v = new Var(av->var->sym);
    filtered_v->is_internal = 1;
    filtered_v->is_filtered = 1;
    e->filtered_args.put(p, (filtered = unique_AVar(filtered_v, e->to)));
  }
  return filtered;
}

// Issue 035: canonical order for an edge's positional arg
// positions. form_MPositionAVar walks the args Map in bucket
// order, which follows the interned MPositions' ADDRESSES (ASLR),
// and analyze_edge's arg loop CREATES the formal/filtered AVars —
// so bucket order set the AVar id-assignment order and made every
// downstream qsort_by_id canonicalization run-dependent (issue 035:
// FA trajectories, clone sets, and generated C varied between
// identical runs). Positional position paths are int-encoded
// (int2Position), so ordering by path is layout-independent.
static int compar_mposition_path(const void *a, const void *b) {
  MPosition *x = *(MPosition **)a, *y = *(MPosition **)b;
  int n = x->pos.n < y->pos.n ? x->pos.n : y->pos.n;
  for (int i = 0; i < n; i++) {
    uintptr_t xi = (uintptr_t)x->pos[i], yi = (uintptr_t)y->pos[i];
    if (xi != yi) return xi < yi ? -1 : 1;
  }
  return x->pos.n - y->pos.n;
}

static void positional_arg_positions_in_order(AEdge *e, Vec<MPosition *> &out) {
  form_MPositionAVar(x, e->args) if (x->key->is_positional()) out.add(x->key);
  if (out.n > 1) qsort(out.v, out.n, sizeof(out[0]), compar_mposition_path);
}

// issues/175: a call followed by its pending-exception check got an edge to
// a contour that can raise. The frontend may have folded the check's test
// (IFACallbacks::provably_constant_isinstance) to "no exception" while no
// resolved callee could raise; re-run that test now, so its answer widens
// and the check's exceptional arm is walked. The check follows the call
// directly, every node of it carrying the call's AST (emit_exc_check).
static void requeue_exc_check(PNode *call, EntrySet *es) {
  IFAAST *ast = call->code ? call->code->ast : nullptr;
  if (!ast) return;
  PNode *n = call;
  for (int i = 0; i < 16 && n && n->cfg_succ.n == 1; i++) {
    n = n->cfg_succ[0];
    if (!n->code || n->code->ast != ast) return;
    if (n->code->kind != Code_IF) continue;
    if (!n->code->exc_check || !n->rvals.n || !n->rvals[0]) return;
    PNode *test = n->rvals[0]->def;
    if (!test || !test->code || test->code->kind != Code_SEND || test->lvals.n != 1) return;
    AVar *r = make_AVar(test->lvals[0], es);
    if (!r->in_send_worklist) {
      r->in_send_worklist = 1;
      fa->send_worklist.enqueue(r);
    }
    return;
  }
}

static void analyze_edge(AEdge *e_arg) {
  Vec<AEdge *> edges;
  make_entry_set(e_arg, edges);
  qsort_by_id(edges);
  for (AEdge *ee : edges) {
    int regular_rets = ee->pnode->lvals.n;
    Vec<MPosition *> arg_positions;
    positional_arg_positions_in_order(ee, arg_positions);
    // verify filters
    for (MPosition *p : arg_positions) {
      AVar *actual = ee->args.get(p);
      AType *filter = ee->match->formal_filters.get(p);
      AType *es_filter = ee->to->filters.get(p);
      if (filter) {
        if (es_filter) filter = type_intersection(filter, es_filter);
      } else
        filter = es_filter;
      if (filter && type_intersection(actual->out, filter) == fa->type_world.bottom_type) goto LskipEdge;
    }
    if (ee->from && ee->from->out_edges.set_add(ee) && ee->to && ee->to->can_raise) requeue_exc_check(ee->pnode, ee->from);
    for (MPosition *p : arg_positions) {
      AVar *actual = ee->args.get(p), *formal = make_AVar(ee->to->fun->args.get(p), ee->to),
           *filtered = get_filtered(ee, p, formal);
      AType *edge_filter = ee->match->formal_filters.get(p);
      if (!edge_filter) continue;
      AType *es_filter = ee->to->filters.get(p);
      AType *filter = es_filter ? type_intersection(edge_filter, es_filter) : edge_filter;
      flow_var_type_permit(filtered, filter);
      for (CreationSet *cs : filter->sorted) cs->ess.set_add(ee->to);
      flow_vars(actual, filtered);
      flow_vars(filtered, formal);
      if (p->pos.n > 1)
        set_container(filtered, get_filtered(ee, p->up, ee->to->args.get(p->up)));
      else if (!actual->contour_is_entry_set && actual->contour != GLOBAL_CONTOUR)  // closure
        set_container(filtered, make_AVar(ee->pnode->rvals[0], ee->from));
    }
    if (ee->match->fun->sym->cont) creation_point(make_AVar(ee->match->fun->sym->cont->var, ee->to), sym_continuation);
    for (int i = 0; i < ee->pnode->lvals.n; i++) flow_vars(ee->to->rets[i], ee->rets.v[i]);
    fill_rets(ee->to, regular_rets + ee->match->fun->out_positions.n);
    for (int o = 0; o < ee->match->fun->out_positions.n; o++) {
      MPosition *p = ee->match->fun->out_positions[o];
      p = p ? p : ee->match->fun->out_positions[o];
      AVar *actual = ee->args.get(p);
      flow_vars(ee->to->rets[o + regular_rets], actual);
    }
    if (!fa->entry_set_done.set_in(ee->to)) {
      fa->entry_set_done.set_add(ee->to);
      if (!ee->match->fun->fa_collected) collect_Vars_PNodes(ee->match->fun);
      for (PNode *p : ee->match->fun->fa_if_PNodes) make_AVar(p->rvals[0], ee->to)->is_if_arg = 1;
      add_es_constraints(ee->to);
    }
  LskipEdge:;
  }
}

static void refresh_top_edge(AEdge *e) {
  MPosition p, *cp;
  p.push(1);
  cp = cannonicalize_mposition(p);
  e->match->formal_filters.put(cp, fa->type_world.any_type);
  AVar *av = make_AVar(sym___main__->var, e->to);
  e->args.put(cp, av);
  e->filtered_args.put(cp, av);
  update_gen(av, av->var->sym->abstract_type);
}

static AEdge *make_top_edge(Fun *top) {
  AEdge *e = new AEdge();
  e->match = new Match(top);
  e->pnode = new PNode();
  Vec<AEdge *> edges;
  make_entry_set(e, edges);
  assert(edges.n == 1);
  sym___main__->var = new Var(sym___main__);
  refresh_top_edge(e);
  return e;
}

// ifa/issues/212: an exported function's root edge. The outside caller
// passes the closure itself and one value of each declared type: a number
// type is that type's abstract value ("some int64"), as a value C returns
// is; any other type is an object, an instance of that class or a
// subclass, and C hands back whichever one the program gave it, so the
// formal receives EVERY such CreationSet (creation_point feeds it). That
// keys on type, never on where an object came from.
static bool export_is_object(Sym *t) { return !t->num_kind; }

static void refresh_export_edge(int i) {
  AEdge *e = fa->export_edges[i];
  Vec<Var *> &vars = *fa->export_vars[i];
  Fun *f = e->match->fun;
  for (int k = 0; k < f->positional_arg_positions.n; k++) {
    MPosition *cp = f->positional_arg_positions[k];
    e->match->formal_filters.put(cp, fa->type_world.any_type);
    AVar *av = make_AVar(vars[k], e->to);
    e->args.put(cp, av);
    e->filtered_args.put(cp, av);
    if (!k)
      update_gen(av, f->sym->abstract_type);
    else {
      Sym *t = f->sym->export_args[k - 1];
      if (!export_is_object(t)) update_gen(av, make_abstract_type(t));
    }
  }
}

static void make_export_edge(Fun *f) {
  Sym *s = f->sym;
  if (f->positional_arg_positions.n != s->export_args.n + 1)
    fail("exported function %s (%s) declares %d argument types for %d formals", s->name ? s->name : "?",
         s->export_name, s->export_args.n, f->positional_arg_positions.n - 1);
  if (f->is_varargs) fail("exported function %s (%s) cannot take varargs", s->name ? s->name : "?", s->export_name);
  // Its C caller cannot supply a closure: only the top level may enclose it.
  if (s->nesting_depth > fa->top_edge->to->fun->sym->nesting_depth + 1)
    fail("exported function %s (%s) is nested in another function, whose variables its C caller cannot supply",
         s->name ? s->name : "?", s->export_name);
  AEdge *e = new AEdge();
  e->match = new Match(f);
  e->pnode = new PNode();
  Vec<AEdge *> edges;
  make_entry_set(e, edges);
  assert(edges.n == 1);
  Vec<Var *> *vars = new Vec<Var *>;
  for (int k = 0; k < f->positional_arg_positions.n; k++) {
    Sym *t = k ? s->export_args[k - 1] : s;
    // The outside caller's actual: a variable of its own, as the top edge's
    // __main__ is, never the type Sym itself.
    Var *v = new Var(new_Sym("__export_arg__"));
    // Contoured on the root's own EntrySet, which every pass resets, so an
    // object formal holds exactly this pass's CreationSets: a global AVar
    // kept a CreationSet a later split had emptied.
    v->is_internal = 1;
    vars->add(v);
    if (k && export_is_object(t)) {
      fa->export_object_classes.add(t);
      fa->export_object_formals.add(vars->last());
      fa->export_object_edges.add(e);
    }
  }
  fa->export_edges.add(e);
  fa->export_vars.add(vars);
  refresh_export_edge(fa->export_edges.n - 1);
}

// A new instance of an exported object formal's class reaches the formal,
// and its root edge is analyzed again: analyze_edge skips an edge with an
// empty argument, as the root's is until the first instance is made.
static void feed_export_formals(CreationSet *cs) {
  for (int i = 0; i < fa->export_object_classes.n; i++) {
    Sym *t = fa->export_object_classes[i];
    if (cs->sym != t && !t->specializers.set_in(cs->sym)) continue;
    AEdge *e = fa->export_object_edges[i];
    // On the EntrySet the root edge enters now: the split stage may move it.
    AVar *av = make_AVar(fa->export_object_formals[i], e->to);
    AType *before = av->out;
    update_gen(av, make_AType(cs));
    if (av->out != before && !e->in_edge_worklist) {
      e->in_edge_worklist = 1;
      fa->edge_worklist.enqueue(e);
    }
  }
}

// Every root's entry contour: the top's, then each exported function's.
static void root_entry_sets(Vec<EntrySet *> &out) {
  if (fa->top_edge && fa->top_edge->to) out.add(fa->top_edge->to);
  for (AEdge *e : fa->export_edges)
    if (e->to) out.add(e->to);
}

static bool is_return_value(AVar *av) {
  EntrySet *es = (EntrySet *)av->contour;
  for (AVar *v : es->rets) if (v == av) return true;
  return false;
}






void fa_print_backward(AVar *v, FILE *fp = 0) {
  if (!fp) fp = stdout;
  Vec<AVar *> done, todo;
  todo.add(v);
  done.set_add(v);
  for (int i = 0; i < todo.n; i++) {
    v = todo[i];
    if (v->var) {
      if (v->var->sym) {
        if (v->var->sym->name)
          fprintf(fp, "%s %d\n", v->var->sym->name, v->var->sym->id);
        else
          fprintf(fp, "%d\n", v->var->sym->id);
      } else
        fprintf(fp, "VAR %p\n", v->var);
    } else
      fprintf(fp, "AVAR %p\n", v);
    int verbose = ifa_verbose < 3 ? 0 : ifa_verbose - 3;
    show_atype(*v->out, fp, verbose);
    fprintf(fp, "\n");
    for (AVar *vv : v->backward) if (vv) {
      if (!done.set_in(vv)) {
        todo.add(vv);
        done.set_add(vv);
      }
    }
  }
}

void fa_dump_var_types(AVar *av, FILE *fp, int verbose = ifa_verbose) {
  Var *v = av->var;
  if (verbose < 2 && (!v->sym->name || v->sym->is_symbol)) return;
  if (!v->sym->in)
    fprintf(fp, "::");
  else if (v->sym->in->name)
    fprintf(fp, "%s::", v->sym->in->name);
  else
    fprintf(fp, "%d::", v->sym->in->id);
  if (v->sym->name)
    fprintf(fp, "%s(%d) ", v->sym->name, v->sym->id);
  else
    fprintf(fp, "(%d) ", v->sym->id);
  if (v->sym->is_constant) {
    if (v->sym->constant)
      fprintf(fp, "\"%s\" ", v->sym->constant);
    else {
      fprintf(fp, "\"");
      fprint_imm(fp, v->sym->imm);
      fprintf(fp, "\" ");
    }
  }
  show_type(*av->out, fp);
  fprintf(fp, "\n");
}

// ifa/issues/041, third hypothesis: the dump is supposed to be read-only,
// but make_AVar/unique_AVar CREATE on miss -- so a -v run mutates FA
// state at a pass boundary, in the middle of iterating structures the
// allocation can touch. Count how often that actually happens before
// changing anything: IFA_DBG_DUMPALLOC reports creations per dump.
static void *fa_dump_contour_for(Var *v, EntrySet *es) {
  if (v->sym->nesting_depth) {
    if (v->sym->nesting_depth != es->fun->sym->nesting_depth + 1) {
      int i = v->sym->nesting_depth - 1;
      if (i >= es->display.n) return nullptr;  // caller has already skipped these
      return (void *)es->display.v[i];
    }
    return (void *)es;
  }
  if (v->is_internal) return (void *)es;
  return GLOBAL_CONTOUR;
}

void fa_dump_types(FA *fa, FILE *fp) {
  Vec<Var *> gvars;
  int dump_creates = 0, dump_finds = 0;
  bool dump_alloc_dbg = getenv("IFA_DBG_DUMPALLOC") != nullptr;
  for (EntrySet *es : fa->ess) {
    Fun *f = es->fun;
    if (f->sym->name)
      fprintf(fp, "function %s (%d) ", f->sym->name, f->sym->id);
    else
      fprintf(fp, "function %d ", f->sym->id);
    fprintf(fp, "entry set with %d edges\n", es->edges.count());
    Vec<Var *> vars;
    f->collect_Vars(vars);
    for (Var *v : vars) {
      if (!v->sym->nesting_depth) {
        gvars.set_add(v);
        continue;
      }
      // make_AVar reads es->display[nesting_depth - 1] for a Var
      // belonging to an ENCLOSING scope, and collect_Vars hands back
      // every Var the Fun mentions regardless of whether THIS EntrySet's
      // display covers it. Out of bounds there returns garbage that
      // unique_AVar dereferences as a contour -- a real and documented
      // SIGSEGV family here (see the note at
      // find_or_make_filtered_entry_set: pyc issue 025's
      // pystone/tictactoe/amaze/othello/score4/voronoi2 crashes).
      //
      // Investigated as the cause of ifa/issues/041's intermittent -v
      // crash and MEASURED NOT TO FIRE on either of that issue's two
      // sighting inputs (bh, pygasus: zero skips under
      // IFA_DBG_DUMPSKIP). So this is hardening, not that fix: an
      // unchecked index into a Vec, on a path where the consequence is
      // known to be a wild dereference, is worth a bound test whether or
      // not it is the bug someone is currently chasing.
      int depth = v->sym->nesting_depth;
      if (depth != f->sym->nesting_depth + 1 && (depth - 1) >= es->display.n) {
        if (getenv("IFA_DBG_DUMPSKIP"))
          fprintf(stderr, "[dumpskip] fun %s var %s depth=%d display=%d\n",
                  f->sym->name ? f->sym->name : "?", v->sym->name ? v->sym->name : "?", depth, es->display.n);
        continue;
      }
      // ifa/issues/041: LOOK UP, never create. make_AVar allocates on
      // miss, so the dump was mutating FA state at a pass boundary --
      // measured on bh: 27, 82 and 8 AVars created in the first three
      // dumps, and `-v` ended the run with total_ess 415 vs 414 and
      // total_css 1578 vs 1577 without it. The verbose dump was
      // perturbing the analysis it exists to measure, which matters more
      // than the crash it was being investigated for: every -v pass
      // trajectory used to verify a change was reading a slightly
      // different analysis than the real compile.
      //
      // A (Var, contour) pair with no AVar was never reached by the
      // analysis, so it has no type to show; skipping it loses nothing.
      void *c = fa_dump_contour_for(v, es);
      AVar *av = c ? v->avars.get(c) : nullptr;
      if (dump_alloc_dbg) {
        if (!av) ++dump_creates;
        else ++dump_finds;
      }
      if (!av) continue;
      fa_dump_var_types(av, fp);
    }
  }
  gvars.set_to_vec();
  fprintf(fp, "globals\n");
  for (Var *v : gvars) if (!v->sym->is_constant && !v->sym->is_symbol) {
      AVar *gav = (AVar *)v->avars.get(GLOBAL_CONTOUR);
      if (dump_alloc_dbg) {
        if (!gav) ++dump_creates;
        else ++dump_finds;
      }
      if (gav) fa_dump_var_types(gav, fp);
  }
  if (dump_alloc_dbg)
    fprintf(stderr, "[dumpalloc] pass creates=%d finds=%d\n", dump_creates, dump_finds);
}



int compar_edge_id(const void *aa, const void *bb) {
  AEdge *a = (*(AEdge **)aa);
  AEdge *b = (*(AEdge **)bb);
  // Reporting-only sort: compare by stable IR sym ids, NOT via
  // make_AVar — creating AVars here both mutates analysis state
  // from a print path and walks es->display for the caller pnode's
  // Var, which reads out of bounds (null es) when the caller is
  // more deeply nested than the callee contour's display (pygasus
  // aborted while printing its violations; pylife hit the same on
  // the issue-033 stage-C branch, where this fix first landed).
  int i = 0, j = 0;
  if (a->pnode && a->pnode->lvals.n) i = a->pnode->lvals[0]->sym->id;
  if (b->pnode && b->pnode->lvals.n) j = b->pnode->lvals[0]->sym->id;
  if (i != j) return (i > j) ? 1 : -1;
  i = a->from ? a->from->id : 0;
  j = b->from ? b->from->id : 0;
  return (i > j) ? 1 : ((i < j) ? -1 : 0);
}




int compar_tv(const void *aa, const void *bb) {
  int i, j, x;
  ATypeViolation *a = (*(ATypeViolation **)aa);
  ATypeViolation *b = (*(ATypeViolation **)bb);
  IFAAST *aast = a->send ? a->send->var->def->code->ast : 0;
  if (!aast) aast = a->av->var->sym->ast;
  IFAAST *bast = b->send ? b->send->var->def->code->ast : 0;
  if (!bast) bast = b->av->var->sym->ast;
  if (!aast || !bast) {
    if (bast) return -1;
    if (aast) return 1;
    goto Lskip;
  }
  if (!aast->pathname() || !bast->pathname()) {
    if (bast->pathname()) return -1;
    if (aast->pathname()) return 1;
  } else {
    int x = strcmp(aast->pathname(), bast->pathname());
    if (x) return x;
  }
  i = aast->line();
  j = bast->line();
  x = (i > j) ? 1 : ((i < j) ? -1 : 0);
  if (x) return x;
Lskip:
  if (a->kind < b->kind) return -1;
  if (b->kind < a->kind) return 1;
  if (a->av && b->av) {
    if (a->av->var && b->av->var) {
      if (a->av->var->sym && b->av->var->sym) {
        i = a->av->var->sym->id;
        j = b->av->var->sym->id;
        x = (i > j) ? 1 : ((i < j) ? -1 : 0);
        if (x) return x;
      }
      i = a->av->var->id;
      j = b->av->var->id;
      x = (i > j) ? 1 : ((i < j) ? -1 : 0);
      if (x) return x;
    }
    i = a->av->id;
    j = b->av->id;
    x = (i > j) ? 1 : ((i < j) ? -1 : 0);
    if (x) return x;
  }
  if (a->send && b->send) {
    i = a->send->id;
    j = b->send->id;
    x = (i > j) ? 1 : ((i < j) ? -1 : 0);
    if (x) return x;
  }
  return 0;
}

static bool extract_ast_loc(IFAAST *ast, cchar **out_filename, int *out_line, int *out_col) {
  if (!ast) return false;
  int sl = ast->source_line();
  if (sl > 0 && ast->pathname()) {
    *out_filename = ast->pathname();
    *out_line = sl;
    *out_col = ast->column();
    return true;
  }
  return false;
}

static bool extract_pnode_loc(PNode *p, cchar **out_filename, int *out_line, int *out_col, int depth = 0) {
  if (!p || depth > 5) return false;
  if (p->code && extract_ast_loc(p->code->ast, out_filename, out_line, out_col)) return true;

  for (PNode *pred : p->cfg_pred) {
    if (pred && pred->code && extract_ast_loc(pred->code->ast, out_filename, out_line, out_col)) return true;
  }

  for (PNode *prev : p->phy) {
    if (extract_pnode_loc(prev, out_filename, out_line, out_col, depth + 1)) return true;
  }

  for (Var *v : p->rvals) {
    if (!v) continue;
    if (v->def && v->def != p && extract_pnode_loc(v->def, out_filename, out_line, out_col, depth + 1)) return true;
  }
  for (Var *v : p->lvals) {
    if (!v) continue;
    if (v->def && v->def != p && extract_pnode_loc(v->def, out_filename, out_line, out_col, depth + 1)) return true;
  }

  for (Var *v : p->rvals) {
    if (!v) continue;
    if (v->sym && extract_ast_loc(v->sym->ast, out_filename, out_line, out_col)) return true;
  }
  for (Var *v : p->lvals) {
    if (!v) continue;
    if (v->sym && extract_ast_loc(v->sym->ast, out_filename, out_line, out_col)) return true;
  }

  return false;
}

// An incoming edge is live when its caller still lists it (an ES's `edges`
// can keep edges from before a split of the caller).
static bool edge_is_live(AEdge *e) {
  if (!e || !e->from || !e->pnode) return false;
  for (int i = 0; i < e->from->out_edge_map.n; i++) {
    Vec<AEdge *> *v = e->from->out_edge_map.v[i].value;
    if (e->from->out_edge_map.v[i].key && v && v->in(e)) return true;
  }
  return false;
}

// Depth-first up the callers. Each contour is visited once: without the
// `seen` set a contour reached along several caller paths was re-walked
// along each, (callers)^depth, and one diagnostic took minutes (a dict
// subclass whose read only raises; issues/221).
static bool extract_contour_user_loc_rec(EntrySet *es, cchar **out_filename, int *out_line, int *out_col, int depth,
                                         Vec<EntrySet *> &seen) {
  if (!es || depth > 10 || !seen.set_add(es)) return false;

  // Only callers that still call it, in a fixed order: `edges` is a hash set
  // that keeps callers a split has moved elsewhere, so the first entry could
  // name a line this contour never served, and which one moved with the ids
  // (ifa/224's numeric_rows_split_by_caller).
  Vec<AEdge *> callers;
  for (AEdge *e : es->edges) if (edge_is_live(e)) callers.add(e);
  if (callers.n > 1) qsort_by_id(callers);
  for (AEdge *e : callers) {
    if (extract_pnode_loc(e->pnode, out_filename, out_line, out_col, depth + 1)) return true;
    if (extract_contour_user_loc_rec(e->from, out_filename, out_line, out_col, depth + 1, seen)) return true;
  }

  if (es->fun) {
    if (extract_ast_loc(es->fun->ast, out_filename, out_line, out_col)) return true;
    if (es->fun->sym && extract_ast_loc(es->fun->sym->ast, out_filename, out_line, out_col)) return true;
  }

  return false;
}

static bool extract_contour_user_loc(EntrySet *es, cchar **out_filename, int *out_line, int *out_col) {
  Vec<EntrySet *> seen;
  return extract_contour_user_loc_rec(es, out_filename, out_line, out_col, 0, seen);
}

// The AVar half of find_violation_user_loc, for a diagnostic that has no
// send (issues/171 #3's numeric-coercion warning).
bool find_avar_user_loc(AVar *av, cchar **out_filename, int *out_line, int *out_col) {
  if (av->var && av->var->def && extract_pnode_loc(av->var->def, out_filename, out_line, out_col)) return true;
  if (av->var && av->var->sym && extract_ast_loc(av->var->sym->ast, out_filename, out_line, out_col)) return true;
  if (av->contour_is_entry_set && av->contour &&
      extract_contour_user_loc((EntrySet *)av->contour, out_filename, out_line, out_col))
    return true;
  if (!av->contour_is_entry_set && av->contour && av->contour != GLOBAL_CONTOUR) {
    CreationSet *cs = (CreationSet *)av->contour;
    if (cs->sym && extract_ast_loc(cs->sym->ast, out_filename, out_line, out_col)) return true;
  }
  return false;
}

bool find_violation_user_loc(ATypeViolation *v, cchar **out_filename, int *out_line, int *out_col) {
  if (v->send && v->send->var && v->send->var->def) {
    if (extract_pnode_loc(v->send->var->def, out_filename, out_line, out_col)) return true;
  }

  if (v->av && v->av->var && v->av->var->def) {
    if (extract_pnode_loc(v->av->var->def, out_filename, out_line, out_col)) return true;
  }

  if (v->send && v->send->var && v->send->var->sym) {
    if (extract_ast_loc(v->send->var->sym->ast, out_filename, out_line, out_col)) return true;
  }

  if (v->av && v->av->var && v->av->var->sym) {
    if (extract_ast_loc(v->av->var->sym->ast, out_filename, out_line, out_col)) return true;
  }

  if (v->send && v->send->contour) {
    if (extract_contour_user_loc((EntrySet *)v->send->contour, out_filename, out_line, out_col)) return true;
  }
  if (v->av && v->av->contour_is_entry_set && v->av->contour) {
    if (extract_contour_user_loc((EntrySet *)v->av->contour, out_filename, out_line, out_col)) return true;
  }

  return false;
}

// ifa/issues/112 family: `fa->type_violations` is populated with
// set_add, so a Vec-as-set iterates in POINTER-HASH order, which moves
// between runs. show_violations already sorted around that to keep
// diagnostics stable; the same order is needed by any consumer whose
// WORK depends on it. PycCompiler::reanalyze promotes fields in this
// order, and the promotion order decides struct slot assignment
// (issues/121) -- so here it is a correctness matter, not cosmetics.
void fa_sorted_type_violations(Vec<ATypeViolation *> &src, Vec<ATypeViolation *> &out) {
  out.clear();
  for (ATypeViolation *v : src) if (v) out.add(v);
  if (out.n > 1) qsort(out.v, out.n, sizeof(out[0]), compar_tv);
}

// ifa/149: is this violation the SELECTOR rval of its send? That branch
// of SEND_ARGUMENT prints `unresolved call 'name'` plus the candidate list
// and never reaches show_illegal_type, so it must never be suppressed as
// "uninformative" however untyped the selector happens to be.
static bool is_selector_violation(ATypeViolation *v) {
  return v->av && v->av->var && v->av->var->sym && v->av->var->sym->is_symbol && v->send && v->send->var &&
         v->send->var->def && v->send->var->def->rvals.n && v->send->var->def->rvals[0] == v->av->var;
}

// ifa/149: a SEND_ARGUMENT whose offending type is BOTTOM is a duplicate.
//
// `collect_argument_type_violations` reports a COMPLETELY FAILED dispatch
// by raising one SEND_ARGUMENT per rval of the send (`for (Var *v :
// p->rvals)`), for every live EntrySet of the enclosing function. Every
// argument is named, not the guilty one -- so one failure at one call site
// becomes (arguments x contours) warnings. On `sudoku3:54` that is fifteen
// lines at a single column, 5 EntrySets x 3 rvals.
//
// The members of that fan whose type is bottom carry no information at
// all: they say "this value has no type", which is exactly what the NOTYPE
// violation for the same AVar says, in the same place, with the value's
// name. Measured over the whole corpus: of 482 such blanks, 479 (99.4%)
// have a `has no type` warning on the SAME SOURCE LINE -- 429 at the same
// column -- and the other 3 sit beside a typed `illegal:` naming a real
// mismatch at the same send. Blanks with no sibling at all: ZERO. So
// nothing is lost by not printing them, and 482 of the corpus's 1947
// warning lines (25%) go away.
//
// This suppresses the REPORT only. The violation still exists and still
// feeds the splitter -- though a bottom type routes nothing there either,
// having no CreationSets to partition.
bool is_uninformative_violation(ATypeViolation *v) {
  if (v->kind != ATypeViolation_kind::SEND_ARGUMENT) return false;
  if (is_selector_violation(v)) return false;
  if (!v->type) return true;
  if (v->type->type && v->type->type->sorted.n) return false;
  return !v->type->sorted.n;
}




static cchar *fn(cchar *s) {
  if (!s) return "<none>";
  cchar *filename = strrchr(s, '/');
  if (filename) return filename + 1;
  return s;
}

void log_var_types(Var *v, Fun *f) {
  if (!v->sym->name || v->sym->is_symbol || v->is_internal) return;
  if (!v->sym->in)
    log(LOG_TEST_FA, "::");
  else if (v->sym->in->name)
    log(LOG_TEST_FA, "%s::", v->sym->in->name);
  else
    log(LOG_TEST_FA, "%d::", v->sym->in->id);
  if (v->sym->name) {
    if (v->sym->line() > 0)
      log(LOG_TEST_FA, "%s(%s:%d) ", v->sym->name, fn(v->sym->filename()), v->sym->source_line());
    else
      log(LOG_TEST_FA, "%s ", v->sym->name);
  } else
    log(LOG_TEST_FA, "(%s:%d) ", fn(v->sym->filename()), v->sym->source_line());
  Vec<CreationSet *> css;
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      AVar *av = v->avars[i].value;
      // this test doesn't take into account nested variables
      if (!f || f->ess.set_in(((EntrySet *)av->contour))) css.set_union(*av->out);
    }
  log(LOG_TEST_FA, "( ");
  Vec<Sym *> syms;
  for (CreationSet *cs : css) if (cs) syms.set_add(cs->sym->type);
  syms.set_to_vec();
  qsort_by_id(syms);
  for (Sym *s : syms) {
    if (s->name)
      log(LOG_TEST_FA, "%s ", s->name);
    else if (s->constant)
      log(LOG_TEST_FA, "\"%s\" ", s->constant);
    else if (s->is_constant) {
      char c[128];
      sprint_imm(c, sizeof(c), s->imm);
      log(LOG_TEST_FA, "\"%s\" ", c);
    }
    if (s->source_line()) log(LOG_TEST_FA, "(%s:%d) ", fn(s->filename()), s->source_line());
  }
  log(LOG_TEST_FA, ")\n");
}

static void collect_results() {
  // collect funs, ess and ess_set
  fa->funs.clear();
  fa->ess.clear();
  for (EntrySet *es : fa->entry_set_done) if (es) {
    fa->funs.set_add(es->fun);
    fa->ess.add(es);
  }
  fa->funs.set_to_vec();
  qsort_by_id(fa->funs);
  // Issue 033 D7: unlike fa->css (sorted a few lines below), fa->ess
  // was left in fa->entry_set_done's WORKLIST-COMPLETION order. No
  // current consumer is order-sensitive to it (each either
  // canonicalizes its own output or performs an order-independent
  // per-(ES,Var) test), so this wasn't a live bug -- but it was a
  // foot-gun: any future direct consumer that assumed sorted order,
  // or ran a greedy/first-match pass over fa->ess, would silently
  // reintroduce this whole class of nondeterminism. Sort once, here,
  // rather than re-auditing every future call site.
  qsort_by_id(fa->ess);
  fa->ess_set.move(fa->entry_set_done);
  // collect css and css_set
  fa->css.clear();
  fa->css_set.clear();
  for (EntrySet *es : fa->ess) {
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *xav = make_AVar(v, es);
      for (AVar *av = xav; av; av = av->lvalue) fa->css_set.set_union(*av->out);
    }
  }
  for (CreationSet *cs : fa->css_set) if (cs) fa->css.add(cs);
  qsort_by_id(fa->css);
  // print results
  if (ifa_verbose) fa_dump_types(fa, stdout);
  if (fgraph_pass_contours) {
    char fn[2048];
    strcpy(fn, fa->fn);
    snprintf(fn + strlen(fn), sizeof(fn) - strlen(fn), ".%d", analysis_pass);
    graph_contours(fa, fn);
  }
}

static bool empty_type_minus_partial_applications(AType *a) {
  for (CreationSet *aa : *a) if (aa) {
    if (aa->sym == sym_closure && (aa->defs.n || bound_site_of(aa))) continue;
    if (aa->sym->is_unique_type) continue;
    return false;
  }
  return true;
}

static AType *type_minus_partial_applications(AType *a) {
  AType *r = new AType();
  for (CreationSet *aa : *a) if (aa) {
    if (aa->sym == sym_closure && (aa->defs.n || bound_site_of(aa))) continue;
    r->set_add(aa);
  }
  r = type_cannonicalize(r);
  return r;
}

// ifa/issues/098 (second defect): `EntrySet::out_edge_map` is never
// reset -- `get_AEdges` reads it to reuse the same AEdge across passes,
// so clearing it would mint fresh edges every pass and destroy every
// `e->to` binding the splitter's cross-pass routing depends on. An
// entry therefore survives from the FIRST pass in which the send
// dispatched, and "entry exists" is NOT "dispatched this pass".
// `EntrySet::out_edges` is the per-pass fact -- `clear_es` empties it
// and `analyze_edge` re-adds an edge only after its filter gate passes
// -- so an entry none of whose edges are in `from->out_edges` means
// dispatch failed COMPLETELY this pass, and must be reported exactly
// like a missing entry. Without this the `else` arm runs, finds no
// analyzed edge to inspect, and reports nothing: dispatch failure is
// silent (mastermind2 compiles rc=0 with `if`s stuck on bottom
// conditions because `__pyc__` has no `list.__lt__` -- issues/122).
static bool dispatched_this_pass(EntrySet *from, Vec<AEdge *> *m) {
  if (!m) return false;
  for (AEdge *me : *m) if (me && from->out_edges.set_in(me)) return true;
  return false;
}

// ifa/178, ifa/170: an edge's binding (`e->to`) is a DECISION, kept across
// passes, and its target's `filters` name the CreationSets it was made for.
// When those CreationSets are re-minted by a later split, every copy of a
// fanned edge can end up filtered against CreationSets that no longer flow:
// `analyze_edge` skips each one (no type overlap), nothing reaches the
// callee, so no demand ever re-fans it, and the call is bottom. That is a
// stale decision hiding itself (deepcopy_objects, once nil stayed in ->type: the
// bound `node.args.__getitem__` routed to contours filtered on tuples
// #1138/#1143/#1149 while `node.args` held #1088/#1230/#1231/#1236).
//
// Asked at quiescence: a skipped edge is unbound only when some CreationSet
// it carries is admitted by NO edge that ran this pass, i.e. the call has
// actually lost part of its dispatch. A fanned copy idle because another
// copy covers its CreationSet is left alone. The unbound edge is routed
// afresh on the next pass by make_entry_set, which is filter-aware.
static int route_new_classes();

static int reroute_uncovered_edges() {
  int n = 0;
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_send_PNodes) {
      if (p->prim) continue;
      Vec<EntrySet *> ess;
      f->ess.set_intersection(fa->ess_set, ess);
      for (EntrySet *from : ess) if (from) {
        if (!from->live_pnodes.set_in(p)) continue;
        Vec<AEdge *> *m = from->out_edge_map.get(p);
        if (!m) continue;
        Vec<AEdge *> stale;
        for (AEdge *e : *m)
          if (e && e->to && e->match && !from->out_edges.set_in(e)) stale.add(e);
        for (AEdge *e : stale) {
          bool uncovered = false;
          form_MPositionAVar(x, e->args) {
            if (uncovered || !x->key->is_positional() || !x->value) continue;
            AType *t = x->value->out;
            if (AType *ff = e->match->formal_filters.get(x->key)) t = type_intersection(t, ff);
            for (CreationSet *c : t->sorted) {
              bool covered = false;
              for (AEdge *g : *m) {
                if (!g || g->fun != e->fun || !g->to || !from->out_edges.set_in(g)) continue;
                AType *gf = g->to->filters.get(x->key);
                if (!gf || gf->set_in(c)) { covered = true; break; }
              }
              if (!covered) { uncovered = true; break; }
            }
          }
          if (!uncovered) continue;
          if (getenv("IFA_DBG_REROUTE"))
            fprintf(stderr, "[reroute] p=%d from=es%d %s -> %s/es%d\n", analysis_pass, from->id,
                    f->sym->name ? f->sym->name : "?", e->fun && e->fun->sym->name ? e->fun->sym->name : "?", e->to->id);
          e->to->edges.del(e);
          e->to = 0;
          e->filtered_args.clear();
          ++n;
        }
      }
    }
  }
  // After the stale check, which would unbind a copy made here before it
  // has ever run.
  n += route_new_classes();
  n += join_class_contours();
  return n;
}

// for each call site, check that all args are covered
static void collect_argument_type_violations() {
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_send_PNodes) {
      if (p->prim) continue;  // primitives handled elsewhere
      Vec<EntrySet *> ess;
      f->ess.set_intersection(fa->ess_set, ess);
      for (EntrySet *from : ess) if (from) {
        if (!from->live_pnodes.set_in(p)) continue;
        Vec<AEdge *> *m = from->out_edge_map.get(p);
        if (m) fa->dbg_dispatch_total_sites++;
        if (!dispatched_this_pass(from, m)) {
          if (m) fa->dbg_dispatch_fail_sites++;
          if (p->code->partial == Partial_NEVER) {
            if (m) fa->dbg_dispatch_fail_reported++;
            for (Var *v : p->rvals) {
              AVar *av = make_AVar(v, from);
              type_violation(ATypeViolation_kind::SEND_ARGUMENT, av, av->out, make_AVar(p->lvals[0], from));
            }
          }
        } else {
          Vec<AVar *> actuals;
          for (AEdge *me : *m) {
            if (!from->out_edges.set_in(me)) continue;
            form_MPositionAVar(x, me->args) if (x->key->is_positional()) actuals.set_add(x->value);
          }
          for (AVar *av : actuals) if (av) {
            Vec<AType *> filters;
            for (AEdge *e : *m) {
              if (!from->out_edges.set_in(e)) continue;
              form_MPositionAVar(x, e->args) {
                if (x->value != av) continue;
                if (!x->key->is_positional()) continue;
                MPosition *p = x->key;
                AVar *filtered = e->filtered_args.get(p);
                if (filtered) filters.add(filtered->out);
              }
            }
            AType *t = type_diff_all(av->out, filters);
            if (!empty_type_minus_partial_applications(t)) {
              t = type_minus_partial_applications(t);
              type_violation(ATypeViolation_kind::SEND_ARGUMENT, av, t, make_AVar(p->lvals[0], from));
            }
          }
        }
      }
    }
  }
}

// issues/170: a member lookup that found NOTHING. `o.m` is a
// P_prim_period, and when no CreationSet of `o` has `m` its result is
// simply left bottom -- nothing reported it, so the failure surfaced only
// downstream, as an untyped value or as "illegal call argument" on the
// arguments of the call that followed (`with` on a non-context-manager
// reported its `__exit__(None, None, None)` Nones). Asked on the converged
// types: the receiver is typed and the lookup still produced nothing. A
// union receiver with the member on SOME of its classes has a typed result
// and is not reported here.
static void collect_member_violations() {
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_send_PNodes) {
      if (!p->prim || p->prim->index != P_prim_period) continue;
      Vec<EntrySet *> ess;
      f->ess.set_intersection(fa->ess_set, ess);
      for (EntrySet *from : ess) if (from) {
        if (!from->live_pnodes.set_in(p)) continue;
        AVar *result = make_AVar(p->lvals[0], from);
        AVar *obj = make_AVar(p->rvals[1], from);
        AVar *selector = make_AVar(p->rvals[3], from);
        if (result->out != fa->type_world.bottom_type) continue;
        if (obj->out == fa->type_world.bottom_type || selector->out == fa->type_world.bottom_type) continue;
        // ifa/178: a read on None alone is CPython's AttributeError at run
        // time, not a compile error (gate_send). A well-formed program can
        // hold one on a path that never executes: expr_evaluator's
        // `evaluate(e.rhs)` under `kind == 1` reaches a unary node's
        // `rhs = None`, because nothing ties `kind` to the node.
        // Ask it of the CONVERGED receiver, not of `gates_flow`: the gate is
        // set the first time the walk sees the receiver as None-only, which
        // is a transient (`x = None` reaches `x` before `x = (1, 2)` does),
        // and it is released only when the result gains a type. A
        // `{None, tuple}` receiver whose tuple lacks the member keeps the
        // stale gate, so `x.count(1)` was not reported at all: permissive
        // compiled it to a "getter not resolved" abort, and --strict crashed
        // in codegen on the untyped result.
        if (receiver_is_only_nil(obj)) continue;
        type_violation(ATypeViolation_kind::MEMBER, selector, obj->out, result);
      }
    }
  }
}

// ifa/201: these three are views of one census, `atype_repr` (repr.h), which
// is the only place that decides what a union's members are.
bool mixed_basics(AVar *av) { return atype_repr(av->out).mixed_basics(); }

// ifa/188: a numeric scalar in one union with a pointer-shaped value (an
// instance, a bound method, a list) has no representation either. Codegen
// puts the union in a pointer-sized `_CG_any` and stores the int AS a pointer,
// so `0` reads as a null receiver and a class-tag dispatch dereferences it:
// `x = 0` / `x = A()` / `print(x)` printed `A` for CPython's `0`, and 188's
// `{int64, B.f bound method}` aborted in `__str__` dispatch. `None` is not
// pointer-shaped here -- {None, scalar} has its own rule (issues/048), since a
// null test separates it except at a dispatch.
//
// What counts as None here is `repr_is_unit`.
bool scalar_with_pointer(AType *t) { return atype_repr(t).scalar_with_pointer(); }

static bool only_phy_or_phi_uses(Var *v) {
  for (PNode *p : v->uses) {
    if (p->code) {
      if (p->code->kind == Code_SEND && p->prim && 
          (p->prim->index == P_prim_isinstance || p->prim->index == P_prim_is)) {
        continue;
      }
      return false;
    }
  }
  return true;
}

// A property of the Var, asked once per contour. A variable with many uses
// that all qualify (pyc's exception slot: a test after every call) is
// answered from a memo, or the scan is contours x uses. The memo lasts one
// collection.
static std::unordered_map<Var *, bool> only_phy_or_phi_memo;
static bool is_only_used_by_phy_or_phi(Var *v) {
  if (!v) return false;
  if (v->uses.n <= 8) return only_phy_or_phi_uses(v);
  auto it = only_phy_or_phi_memo.find(v);
  if (it == only_phy_or_phi_memo.end()) it = only_phy_or_phi_memo.emplace(v, only_phy_or_phi_uses(v)).first;
  return it->second;
}

static void collect_var_type_violations() {
  only_phy_or_phi_memo.clear();
  // collect NOTYPE violations
  for (EntrySet *es : fa->ess) {
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *av = make_AVar(v, es);
      if (av->live_arg && !av->var->sym->is_fake && !av->var->is_internal && av->out == fa->type_world.bottom_type &&
          !is_Sym_OUT(av->var->sym)) {
        // ifa/issues/040: dump the receiver's CreationSet(s) for each
        // NOTYPE violation -- added while tracing an empty-list
        // literal (e.g. `k = []`) failing to type-check ONLY when a
        // non-empty list of some other concrete element type also
        // exists in the program. `arg[N] out.sorted.n` shows whether
        // this ES's formal is genuinely monomorphic (n==1, one
        // CreationSet) or still a union at violation-collection time
        // -- the empty-list case turned out to be the former (its own
        // dedicated ES, not shared with the non-empty list's), which
        // ruled out CreationSet-equivalence merging
        // (`clone.cc:determine_basic_clones`'s `cs1->vars.n !=
        // cs2->vars.n` check already keeps them apart) as the cause.
        if (getenv("PYC_DBG_NOTYPE")) {
          fprintf(stderr, "NOTYPE: var=%s fun=%s(%p) es=%p live=%d uses.n=%d\n",
                  v->sym->name ? v->sym->name : "?", es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?",
                  (void *)es->fun, (void *)es, v->live, v->uses.n);
          for (int argi = 0; argi < es->args.n; argi++) {
            if (!es->args.v[argi].key) continue;
            AVar *aav = es->args.v[argi].value;
            fprintf(stderr, "  arg[%d] var=%s out.n=%d out.sorted.n=%d\n", argi,
                    aav && aav->var && aav->var->sym->name ? aav->var->sym->name : "?", aav && aav->out ? aav->out->n : -1,
                    aav && aav->out ? aav->out->sorted.n : -1);
            if (aav && aav->out) {
              for (CreationSet *cs : aav->out->sorted) {
                fprintf(stderr, "    cs sym=%s vars.n=%d\n", cs && cs->sym && cs->sym->name ? cs->sym->name : "?",
                        cs ? cs->vars.n : -1);
              }
            }
          }
        }
        type_violation(ATypeViolation_kind::NOTYPE, av, av->out, nullptr, nullptr);
      }
    }
  }
  if (!fa->permit_boxing) {
    // collect BOXING violations
    for (EntrySet *es : fa->ess) {
      for (Var *v : es->fun->fa_all_Vars) {
        AVar *av = make_AVar(v, es);
        // ifa/issues/050 3b: a global cell that NOTHING READS is
        // unobservable, so the union of its stores cannot be wrong. This
        // cannot be phrased as a liveness test -- Var::live is set by
        // dead-code elimination, which runs after this (see the sibling
        // check below for the same trap) -- but FA already knows the
        // consumer set during analysis, and that is the property that
        // actually matters here. Only global cells: a local with no
        // consumers is a different situation and still worth reporting.
        if (av->contour == GLOBAL_CONTOUR) {
          int readers = 0;
          for (AVar *c : av->forward) if (c) ++readers;
          if (getenv("PYC_DBG_GCELL") && av->var && av->var->sym && av->var->sym->name)
            fprintf(stderr, "[gcell] %s readers=%d mixed=%d\n", av->var->sym->name, readers, mixed_basics(av) ? 1 : 0);
          if (!readers) continue;
        }
        if ((!is_only_used_by_phy_or_phi(av->var) || bound_recv_vars->count(av->var)) &&
            (mixed_basics(av) || scalar_with_pointer(av->out)))
          type_violation(ATypeViolation_kind::BOXING, av, av->out, nullptr, nullptr);
      }
    }
    // ifa/issues/039: report the definite-assignment fact computed by
    // find_maybe_unbound (ssu.cc). It is a CFG property, not a type
    // one, so it rides on Var rather than on the AVar's type -- but it
    // is reported as an ATypeViolation so it inherits the existing
    // severity plumbing: error under --strict, warning under
    // --permissive, with no new flags. The phi/phy carriers are skipped
    // for the same reason BOXING skips them: they are plumbing, and
    // reporting one names an internal Var instead of the user's.
    for (EntrySet *es : fa->ess) {
      for (Var *v : es->fun->fa_all_Vars) {
        AVar *av = make_AVar(v, es);
        if (is_only_used_by_phy_or_phi(av->var)) continue;
        // Named locals only. 549 of the 550 flags on the issue's repro
        // are compiler-generated temporaries with no name -- normal in
        // lowered code, and reporting one names an internal Var rather
        // than anything the user wrote. The FLAG stays set on them,
        // because the non-strict default-initialisation wants exactly
        // those slots; it is only the diagnostic that filters.
        // No `av->var->live` test: Var::live is set by dead-code
        // elimination, which runs AFTER this -- it is 0 for everything
        // here, so requiring it silently suppressed every report. Same
        // ordering trap as Var::is_formal (set by build_patterns, also
        // later), which is why the SSU pass reads formals from
        // f->sym->has instead.
        if (av->var && av->var->sym && av->var->sym->name && av->var->sym->maybe_unbound)
          type_violation(av->var->sym->definitely_unbound ? ATypeViolation_kind::DEFINITELY_UNBOUND
                                                          : ATypeViolation_kind::MAYBE_UNBOUND,
                         av, av->out, nullptr, nullptr);
      }
    }
    for (CreationSet *cs : fa->css) {
      for (AVar *av : cs->vars) {
        if (!av->var || !is_only_used_by_phy_or_phi(av->var)) {
          if (mixed_basics(av) || scalar_with_pointer(av->out))
            type_violation(ATypeViolation_kind::BOXING, av, av->out, nullptr, nullptr);
        }
      }
    }
    // issues/048, issues/171 #7: a {None, scalar} union dispatched on
    // (other than for truthiness, where None and zero agree) has no
    // representation -- a null test cannot tell None from 0. Codegen
    // refuses that dispatch (poly_dispatch_nil_scalar_receiver), but a
    // codegen refusal is invisible to FA, so a union pyc INVENTED -- two
    // creation points on one start-merged CreationSet, one writing None
    // and one an int -- was refused instead of split. Reporting it here
    // makes it a DEMAND the violation backtrack can take to the merged
    // CreationSet. Same receiver test and exemption as codegen's.
    // At FA time a method call is `P_prim_period(obj, sel)` (then a call
    // of the bound method); obj is rvals[1], the selector rvals[3].
    //
    // issues/183: an OPERATOR is the same dispatch, and it was missed. `x + 5`
    // is a send whose rvals[0] is the selector symbol (`__add__`) and whose
    // operands follow -- no period -- so a {None, int} operand compiled in
    // every mode, the None arm was dropped, and None read as 0 where
    // CPython raises TypeError. Every operand is checked: `5 + x` and
    // `x == 0` cannot tell None from 0 either.
    //
    // issues/048: `{None, S}` for ONE numeric scalar S now has a
    // representation, S and a None flag, and its dispatch tests the flag.
    // What stays refused is None beside several scalars, which has none.
    auto nil_scalar = [](AVar *v) {
      if (!v || !v->out) return false;
      if (atype_repr(v->out).nil_scalar()) return false;
      bool has_nil = false, has_scalar = false;
      for (CreationSet *cs : v->out->sorted) if (cs && cs->sym) {
        if (cs->sym->type == sym_nil_type) has_nil = true;
        else if (cs->sym->type && cs->sym->type->num_kind) has_scalar = true;
      }
      return has_nil && has_scalar;
    };
    auto truthiness = [](Sym *sel) {
      return !strcmp(sel->name, "__pyc_to_bool__") || !strcmp(sel->name, "__bool__") || !strcmp(sel->name, "__not__");
    };
    for (EntrySet *es : fa->ess) {
      for (PNode *p : es->fun->fa_all_PNodes) {
        if (!es->live_pnodes.set_in(p)) continue;
        if (p->prim) {
          if (p->prim->index != P_prim_period || p->rvals.n < 4) continue;
          Sym *sel = p->rvals[3]->sym;
          if (!sel || !sel->name || truthiness(sel)) continue;
          AVar *recv = make_AVar(p->rvals[1], es);
          if (nil_scalar(recv)) type_violation(ATypeViolation_kind::BOXING, recv, recv->out, nullptr, nullptr);
          continue;
        }
        if (!p->code || p->code->kind != Code_SEND || p->rvals.n < 2) continue;
        Sym *sel = p->rvals[0]->sym;
        if (!sel || !sel->is_symbol || !sel->name || truthiness(sel)) continue;
        for (int i = 1; i < p->rvals.n; i++) {
          AVar *opnd = make_AVar(p->rvals[i], es);
          if (nil_scalar(opnd)) type_violation(ATypeViolation_kind::BOXING, opnd, opnd->out, nullptr, nullptr);
        }
      }
    }
    // ifa/134: a RECORD (fixed-arity, field-per-position -- a tuple) whose
    // fields differ in type, indexed by a key that is not a single constant.
    // `index_object` then flows EVERY field into the result, and the record
    // has no runtime-indexable layout: the program compiled clean and died
    // in the emitted code with "list element type mismatch" once
    // `tuple.__getitem__` stopped cloning its key per constant
    // (tests/nested_tuple_repr, tuple_unpack_target_arity_union,
    // test_heapq). A genuinely runtime key is an error; a key that is a
    // MERGE of constants is exactly the demand ifa/151's CONST_DEMAND
    // answers, by backtracking from this violation to the merged formal.
    for (EntrySet *es : fa->ess) {
      for (PNode *pn : es->fun->fa_send_PNodes) {
        if (!pn || !pn->prim || pn->prim->index != P_prim_index_object) continue;
        int o = pn->rvals.v[0]->sym == sym_primitive ? 2 : 1;
        if (pn->rvals.n < o + 2) continue;
        AVar *vec = make_AVar(pn->rvals[o], es);
        AVar *index = make_AVar(pn->rvals[o + 1], es);
        if (!vec->out || !index->out || !index->out->n) continue;
        for (CreationSet *cs : vec->out->sorted) {
          if (!cs || !cs->sym || cs->sym->is_vector || cs->vars.n < 2) continue;
          // Sequences only. The frontend also lowers other record accesses
          // (closures, instances) through index_object; those are not user
          // indexing and have their own layout rules.
          if (!is_tuple_instance_cs(cs) && cs->sym != sym_list) continue;
          int i;
          if (get_obj_index(index, &i, cs->vars.n)) continue;
          // Only when the fields' UNION has no representation: a NUMERIC
          // scalar mixed with anything else (`(2, "medium")`, `(1, (2, 3))`).
          // Pointers of any kind -- instances, strings, containers -- share
          // one pointer-sized slot and index fine: `[[1, 2], "hello"]`
          // iterated by `for` is correct today (tests/isinstance_dynamic).
          Vec<Sym *> nums;
          int others = 0;
          for (AVar *fv : cs->vars)
            if (fv && fv->out)
              for (CreationSet *c : fv->out->type->sorted) {
                if (!c || !c->sym || c->sym == sym_nil_type) continue;
                Sym *ty = c->sym->type ? c->sym->type : c->sym;
                if (ty->num_kind) nums.set_add(ty); else ++others;
              }
          if (nums.set_count() && (others || nums.set_count() > 1)) {
            // issues/196 probe: PYC_DBG_IDXREC=1 names the record and who made it.
            if (getenv("PYC_DBG_IDXREC")) {
              fprintf(stderr, "IDXREC p=%d fn=%s es=%d cs=%d sym=%s fields=%d defs=%d split_origin=%d\n", analysis_pass,
                      es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?", es->id, cs->id,
                      cs->sym->name ? cs->sym->name : "?", cs->vars.n, cs->defs.set_count(),
                      cs->split_origin ? cs->split_origin->id : -1);
              for (int k = 0; k < cs->vars.n && k < 6; k++) {
                fprintf(stderr, "  field %d:", k);
                if (cs->vars[k] && cs->vars[k]->out)
                  for (CreationSet *c : cs->vars[k]->out->type->sorted) if (c && c->sym)
                    fprintf(stderr, " %s", c->sym->name ? c->sym->name : "?");
                fprintf(stderr, "\n");
              }
              int nd = 0;
              for (AVar *d : cs->defs) if (d && nd++ < 12) {
                EntrySet *de = d->contour_is_entry_set ? (EntrySet *)d->contour : nullptr;
                Sym *ds = d->var ? d->var->sym : nullptr;
                fprintf(stderr, "  def in=%s es=%d at %s:%d\n",
                        de && de->fun && de->fun->sym && de->fun->sym->name ? de->fun->sym->name : "(cs)", de ? de->id : -1,
                        ds && ds->ast ? ds->ast->pathname() : "?", ds && ds->ast ? ds->ast->line() : 0);
              }
            }
            type_violation(ATypeViolation_kind::PRIMITIVE_ARGUMENT, index, index->out, nullptr, nullptr);
            break;
          }
        }
      }
    }
  }
  if (fa->no_unused_instance_variables) {
    for (CreationSet *cs : fa->css) {
      for (AVar *av : cs->vars) {
        if (av->live_arg && av->out == fa->type_world.bottom_type) type_violation(ATypeViolation_kind::NOTYPE, av, av->out, nullptr, nullptr);
      }
    }
  }
}

void initialize_Sym_for_fa(Sym *s) {
  if (s->is_symbol || s->is_fun || s->type_kind) s->abstract_type = make_abstract_type(s);
  if (s->is_fun || s->is_pattern || s->type_kind) for (Sym *ss : s->has) if (!ss->var) ss->var = new Var(ss);
  if (s->type_kind && s->element) s->element->var = new Var(s->element);
}

static void initialize_symbols() { for (Sym *s : fa->pdb->if1->allsyms) initialize_Sym_for_fa(s); }

static void initialize_primitives() {
  for (Prim *p : fa->pdb->if1->primitives->prims) {
    p->args.clear();
    int n = p->nargs < 0 ? -p->nargs : p->nargs;
    for (int i = 0; i < n - 1; i++) {
      switch (p->arg_types[i]) {
        case PRIM_TYPE_ALL:
          p->args.add(fa->type_world.top_type);
          break;
        case PRIM_TYPE_ANY:
          p->args.add(fa->type_world.any_type);
          break;
        case PRIM_TYPE_SYMBOL:
          p->args.add(fa->type_world.symbol_type);
          break;
        case PRIM_TYPE_STRING:
          p->args.add(fa->type_world.string_type);
          break;
        case PRIM_TYPE_SIZE:
          p->args.add(fa->type_world.size_type);
          break;
        case PRIM_TYPE_TUPLE:
          p->args.add(fa->type_world.tuple_type);
          break;
        case PRIM_TYPE_CONT:
          p->args.add(make_abstract_type(sym_continuation));
          break;
        case PRIM_TYPE_REF:
          p->args.add(make_abstract_type(sym_ref));
          break;
        case PRIM_TYPE_ANY_NUM_A:
          p->args.add(fa->type_world.anynum_kind);
          break;
        case PRIM_TYPE_ANY_NUM_B:
          p->args.add(fa->type_world.anynum_kind);
          break;
        case PRIM_TYPE_ANY_INT_A:
          p->args.add(fa->type_world.anyint_type);
          break;
        case PRIM_TYPE_ANY_INT_B:
          p->args.add(fa->type_world.anyint_type);
          break;
        default:
          assert(!"case");
          break;
      }
    }
  }
}

static void initialize_global(Sym *s) {
  if (!s->var) s->var = new Var(s);
  add_var_constraint(make_AVar(s->var, (EntrySet *)GLOBAL_CONTOUR));
}

static void initialize() {
  if1->callback->finalize_functions();
  fa->type_world.bottom_type = type_cannonicalize(new AType());
  fa->type_world.bottom_type->type = fa->type_world.bottom_type;
  fa->type_world.void_type = make_abstract_type(sym_void_type);
  fa->type_world.any_type = make_abstract_type(sym_any);
  fa->type_world.top_type = type_union(fa->type_world.any_type, fa->type_world.void_type);
  fa->type_world.bool_type = make_abstract_type(sym_bool);
  Immediate imm;
  imm.v_bool = 1;
  fa->type_world.true_type = make_abstract_type(if1_const(if1, sym_bool, "true", &imm));
  imm.v_bool = 0;
  fa->type_world.false_type = make_abstract_type(if1_const(if1, sym_bool, "false", &imm));
  fa->type_world.size_type = make_abstract_type(sym_size);
  fa->type_world.symbol_type = make_abstract_type(sym_symbol);
  fa->type_world.string_type = make_abstract_type(sym_string);
  fa->type_world.anyint_type = make_abstract_type(sym_anyint);
  fa->type_world.function_type = make_abstract_type(sym_function);
  fa->type_world.anynum_kind = make_abstract_type(sym_anynum);
  fa->type_world.anytype_type = make_abstract_type(sym_anytype);
  fa->type_world.nil_type = make_abstract_type(sym_nil_type);
  fa->type_world.unknown_type = make_abstract_type(sym_unknown_type);
  fa->type_world.tuple_type = make_abstract_type(sym_tuple);
  initialize_global(sym_nil);
  initialize_global(sym_empty_list);
  initialize_global(sym_empty_tuple);
  initialize_global(sym_unknown);
  initialize_global(sym_void);
  census.work_edges = census.work_sends = census.work_escons = 0;  // ifa/111 probe
  fa->edge_worklist.clear();
  fa->send_worklist.clear();
  initialize_symbols();
  initialize_primitives();
  build_arg_positions(fa);
  build_patterns(fa);
}

// ifa/207: the flow runs that make up one numbered pass. The frontend's
// structural reanalyze() can ask for another run without extend_analysis
// running, so the pass counter does not advance (pass 0 on plcfrs is six
// runs). pass_timer used to restart() here, which dropped every run but the
// last from the pass's time while match_timer kept them, so -v printed
// `match` larger than the pass. The numbered-pass boundary zeroes the timers
// (accumulate()); within a pass, later runs snap() instead of restarting.
static int pass_runs = 0;
static void initialize_pass() {
  ++standing_generation;  // ifa/207: a run re-derives its types from bottom
  if (pass_runs)
    pass_timer.snap();  // a later run of the same pass: keep the time since the last one
  else
    pass_timer.start();
  ++pass_runs;
  fa->dbg_dispatch_fail_sites = 0;      // ifa/issues/098 second defect
  fa->dbg_dispatch_fail_reported = 0;
  fa->dbg_dispatch_total_sites = 0;
  fa->type_violations.clear();
  fa->type_world.type_violation_hash.clear();
  fa->entry_set_done.clear();
  // ifa/issues/074 (IFA_DBG_INCOMPAT): these are incremented by
  // extend_analysis, which runs AFTER complete_pass, so shadow them here
  // for the probe before the reset wipes the previous pass's tally.
  census.ld_dup_es = fa->dup_split_attempts;
  census.ld_dup_cs = fa->cs_dup_split_attempts;
  census.ld_churn = fa->rederive_churn;
  fa->dup_split_attempts = 0;  // issue 033 stage A per-pass counter
  fa->cs_dup_split_attempts = 0;  // issue 033 D5 per-pass counter
  fa->rederive_churn = 0;         // issue 074: the guard's real input
  fa->dirty_avar_count = 0;    // issue 033 M4 probe
  fa->examined_avar_count = 0;  // issue 033 M4 probe
  refresh_top_edge(fa->top_edge);
  for (int i = 0; i < fa->export_edges.n; i++) refresh_export_edge(i);
}

// ifa/225: `out_edges` is a hash set. Which edge of a cycle is the BACK edge
// depends on the visit order, and record_backedges routes on it, so walk in
// id order: the answer must not move when unrelated ids do.
static void sorted_out_edges(EntrySet *es, Vec<AEdge *> &out) {
  for (AEdge *e : es->out_edges) if (e) out.add(e);
  qsort_by_id(out);
}

static void mark_es_backedges(EntrySet *es, Accum<EntrySet *> &ess) {
  ess.add(es);
  es->dfs_color = DFS_grey;
  Vec<AEdge *> out;
  sorted_out_edges(es, out);
  for (AEdge *e : out) {
    if (e->to->dfs_color == DFS_white)
      mark_es_backedges(e->to, ess);
    else {
      if (e->to->dfs_color == DFS_grey) {
        e->es_backedge = 1;
        e->to->backedges.add(e);
      }
    }
  }
  es->dfs_color = DFS_black;
}

static void compute_recursive_entry_sets() {
  Accum<EntrySet *> ess;
  Vec<EntrySet *> roots;
  root_entry_sets(roots);
  for (EntrySet *r : roots)
    if (r->dfs_color == DFS_white) mark_es_backedges(r, ess);
  for (EntrySet *es : ess.asvec) es->dfs_color = DFS_white;
}

static void mark_es_cs_backedges(CreationSet *cs, Accum<EntrySet *> &ess, Accum<CreationSet *> &css);
static void mark_es_cs_backedges(EntrySet *es, Accum<EntrySet *> &ess, Accum<CreationSet *> &css);

static void mark_es_cs_backedges(CreationSet *cs, Accum<EntrySet *> &ess, Accum<CreationSet *> &css) {
  css.add(cs);
  cs->dfs_color = DFS_grey;
  for (EntrySet *es : cs->ess) if (es) {
    if (es->dfs_color == DFS_white)
      mark_es_cs_backedges(es, ess, css);
    else if (es->dfs_color == DFS_grey)
      es->cs_backedges.add(cs);
  }
  cs->dfs_color = DFS_black;
}

static void mark_es_cs_backedges(EntrySet *es, Accum<EntrySet *> &ess, Accum<CreationSet *> &css) {
  ess.add(es);
  es->dfs_color = DFS_grey;
  Vec<AEdge *> out;
  sorted_out_edges(es, out);
  for (AEdge *e : out) {
    EntrySet *es_succ = e->to;
    if (es_succ->dfs_color == DFS_white)
      mark_es_cs_backedges(es_succ, ess, css);
    else if (es_succ->dfs_color == DFS_grey) {
      e->es_cs_backedge = 1;
      es_succ->es_cs_backedges.add(e);
    }
  }
  for (CreationSet *cs : es->creates) if (cs) {
    if (cs->dfs_color == DFS_white)
      mark_es_cs_backedges(cs, ess, css);
    else if (cs->dfs_color == DFS_grey)
      cs->es_backedges.add(es);
  }
  es->dfs_color = DFS_black;
}

// recursion amongst EntrySets and the CreationSets
// created within them, and the EntrySets "created"
// (as in restricted) by those CreationSets
static void compute_recursive_entry_creation_sets() {
  Accum<EntrySet *> ess;
  Accum<CreationSet *> css;
  Vec<EntrySet *> roots;
  root_entry_sets(roots);
  for (EntrySet *r : roots)
    if (r->dfs_color == DFS_white) mark_es_cs_backedges(r, ess, css);
  for (EntrySet *es : ess.asvec) es->dfs_color = DFS_white;
  for (CreationSet *cs : css.asvec) cs->dfs_color = DFS_white;
}

int is_es_recursive(EntrySet *es) {
  if (es->split) return es->split->backedges.n;
  return es->backedges.n;
}

// ifa/issues/212: an edge the split stage groups. Every call edge, and an
// exported function's root edge, which shares its EntrySet with the
// program's own calls and never recurses. Not the top edge, the one caller
// of its contour.
static bool is_split_caller(AEdge *e) {
  if (e->from) return true;
  for (AEdge *x : fa->export_edges) if (x == e) return true;
  return false;
}

static int is_es_recursive(AEdge *e) {
  if (!e->from) return 0;  // a root edge
  EntrySet *es = e->from->split ? e->from->split : e->from;
  for (AEdge *ee : es->backedges) if (ee->pnode == e->pnode && ee->fun == e->fun) return 1;
  return 0;
}

int is_es_cs_recursive(EntrySet *es) {
  if (es->split) return es->split->es_cs_backedges.n;
  return es->es_cs_backedges.n;
}

static int is_es_cs_recursive(AEdge *e) {
  if (!e->from) return 0;  // a root edge
  EntrySet *es = e->from->split ? e->from->split : e->from;
  for (AEdge *ee : es->es_cs_backedges) if (ee->pnode == e->pnode && ee->fun == e->fun) return 1;
  return 0;
}

int is_es_cs_recursive(CreationSet *cs) {
  if (cs->split) return cs->split->es_backedges.n;
  return cs->es_backedges.n;
}

#define SPLIT_TYPE 0
#define SPLIT_SETTER 1

#define SPLIT_VALUE 0

#define SPLIT_EDGES 0
#define SPLIT_DYNAMIC 1

// Issue 033 (stage A): which extend_analysis stage is currently
// driving splits (an FAPassStage value). Set by extend_analysis
// before each split_* stage; forms part of the split-ledger key.

SplitDecision *FA::ledger_find(Fun *afun, int stage, MPosition *pos, AType *partition, uint sig) {
  SplitDecision probe;
  probe.fun = afun;
  probe.stage = stage;
  probe.pos = pos;
  probe.partition = partition;
  probe.sig = sig;
  return split_ledger.get(&probe);
}

SplitDecision *FA::ledger_add(Fun *afun, int stage, MPosition *pos, AType *partition, EntrySet *product, uint sig) {
  SplitDecision *d = new SplitDecision;
  d->fun = afun;
  d->stage = stage;
  d->pos = pos;
  d->partition = partition;
  d->sig = sig;
  d->pass_made = analysis_pass;
  d->product = product;
  SplitDecision *existing = split_ledger.put(d);
  return existing ? existing : d;
}

SplitDecision *FA::ledger_find_cs(uint sig) { return ledger_find(nullptr, 0, nullptr, nullptr, sig); }

SplitDecision *FA::ledger_add_cs(uint sig, CreationSet *product) {
  SplitDecision *d = new SplitDecision;
  d->sig = sig;
  d->pass_made = analysis_pass;
  d->cs_product = product;
  SplitDecision *existing = split_ledger.put(d);
  return existing ? existing : d;
}



// ifa/157 PROBE (IFA_DBG_CONFLEVEL) -- NOT a lever. It counts; it changes
// nothing.
//
// The detector below is EDGE-triggered: it flags an AVar only on the pass
// some writer contributes a type the AVar does not already have. So a union
// is visible for exactly the window in which it FORMS and then the detector
// goes blind -- once `{int64, float64}` has settled every writer is a subset,
// `type_diff` is bottom, and the demand now plainly sitting there is never
// reported again. This probe measures that blindness over ALL irrepresentable
// unions, not just ifa/156's numeric ones: `softrender` flagged=11890
// unflagged=34878 (75% blind), `sudoku4` 1327 / 12662 (90%).
//
// **Closing it buys nothing, and that is measured, not assumed.** The level
// question -- "does this AVar HOLD an irrepresentable union?", asked of the
// converged type, in three formulations including one gated on
// the violation-or-dispatch test of PYC_CONFDEMAND=2 (since deleted) -- was built as PYC_CONFLEVEL, measured, and
// DELETED (2026-09-15). On `softrender` it took stage 1 from 923 candidates
// per pass to 3295 and `d_ess` from 347 to 348; on `sudoku4` it took warnings
// from 39 to 206, which is ifa/146's non-monotone diagnostic. Two reasons,
// both from IFA_DBG_INCOMPAT:
//
//   - 83-87% of confluences never reach a partitioner. Stage 1's only
//     actuator is "split an EntrySet on a FORMAL"; a union on a non-formal
//     rvalue is counted and dropped (`census.tc_skip_rval` = 769 of 923).
//   - In the rest there is nothing to partition -- every in-edge already
//     carries the union, so `etype == stype` (ifa/146's self-blinding).
//
// And the framing was wrong besides: `analyze_to_convergence` drains its
// worklists BEFORE calling `extend_analysis`, so the types every split stage
// reads are ALREADY at a fixed point. This detector was never reading stale
// types, and the `!analyze_again` gate (the cascade gate, once called
// quiescence) is not one -- it tests whether a higher-priority stage acted.
// See ifa/157.
static int conflevel_probe() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_DBG_CONFLEVEL") ? 1 : 0;
  return e;
}

// The level question, over a CONVERGED AType. Same shape as
// `elem_irrepresentable`, which asks it of a container's element channel;
// this asks it of any AVar.
bool atype_irrepresentable(AType *t) { return atype_repr(t).irrepresentable(); }

// ifa/157 probe (IFA_DBG_SEED): where is a mixed-basic union CREATED?
//
// A cycle cannot manufacture a type. If an AVar's type mixes basic kinds but
// NO single writer of it does, then the mix is born here -- several
// single-typed writers meeting. That is the seed, by construction, and it is
// the only place worth fixing: every other contour on the cycle is carrying
// what this one made.
static void seed_probe(AVar *av) {
  cchar *sv = getenv("IFA_DBG_SEED");
  if (!sv || census.seed_reported > 40) return;
  if (analysis_pass < atoi(sv)) return;   // report only from this pass on
  if (!av->in || !av->in->type) return;
  Vec<Sym *> basics;
  for (CreationSet *c : av->in->type->sorted)
    if (c && c->sym && c->sym != sym_nil_type)
      if (Sym *b = to_basic_type(c->sym->type)) basics.set_add(b);
  if (basics.set_count() < 2) return;
  // Does any single writer already carry the mix? Then it is not born here.
  for (AVar *x : av->backward) if (x && x->out && x->out->type) {
    Vec<Sym *> wb;
    for (CreationSet *c : x->out->type->sorted)
      if (c && c->sym && c->sym != sym_nil_type)
        if (Sym *b = to_basic_type(c->sym->type)) wb.set_add(b);
    if (wb.set_count() >= 2) return;
  }
  ++census.seed_reported;
  EntrySet *es = av->contour_is_entry_set ? (EntrySet *)av->contour : nullptr;
  fprintf(stderr, "[SEED] p=%d av=%d var=%s in=%s es=%d line=%d type=", analysis_pass, av->id,
          (av->var && av->var->sym && av->var->sym->name) ? av->var->sym->name : "(anon)",
          (es && es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "(cs)",
          es ? es->id : -1,
          (av->var && av->var->sym && av->var->sym->ast) ? av->var->sym->ast->line() : -1);
  for (CreationSet *c : av->in->type->sorted) if (c && c->sym)
    fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
  fprintf(stderr, "\n");
  // ifa/157: the contour's own formals, so receiver and writers are legible in
  // one report instead of correlated across runs (ids move between passes).
  if (es && es->fun)
    for (MPosition *pp : es->fun->positional_arg_positions) {
      AVar *fa2 = es->args.get(pp);
      if (!fa2 || !fa2->out) continue;
      fprintf(stderr, "    FORMAL av=%d var=%s :", fa2->id,
              (fa2->var && fa2->var->sym && fa2->var->sym->name) ? fa2->var->sym->name : "(anon)");
      for (CreationSet *c : fa2->out->type->sorted) if (c && c->sym)
        fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
      fprintf(stderr, "\n");
    }
  for (AVar *x : av->backward) if (x && x->out && x->out->type->n) {
    EntrySet *xe = x->contour_is_entry_set ? (EntrySet *)x->contour : nullptr;
    fprintf(stderr, "    <- av=%d var=%s in=%s line=%d :", x->id,
            (x->var && x->var->sym && x->var->sym->name) ? x->var->sym->name : "(anon)",
            (xe && xe->fun && xe->fun->sym && xe->fun->sym->name) ? xe->fun->sym->name : "(cs)",
            (x->var && x->var->sym && x->var->sym->ast) ? x->var->sym->ast->line() : -1);
    for (CreationSet *c : x->out->type->sorted) if (c && c->sym)
      fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
    fprintf(stderr, "\n");
  }
}

// pyc issues/225: the stage-0 HOIST. Decline a confluence of user classes
// sharing a user-defined ancestor: that union is legitimate polymorphism,
// dispatched by class tag at run time (shedskin's virtualvars), not a
// precision failure. Default since 2026-12-09.
static void user_ancestors(Sym *c, Vec<Sym *> &out) {
  Vec<Sym *> work;
  work.add(c);
  for (int i = 0; i < work.n; i++)
    for (Sym *b : work[i]->specializes)
      if (b && !b->is_builtin && !work.in(b)) work.add(b);
  for (int i = 1; i < work.n; i++) out.add(work[i]);
}

static bool union_shares_user_ancestor(AType *t) {
  if (!t) return false;
  Vec<Sym *> classes;
  for (CreationSet *c : t->sorted) {
    if (!c || !c->sym) return false;
    if (c->sym == sym_nil_type) continue;
    Sym *s = c->sym;
    if (s->is_builtin || s->type_kind != Type_RECORD || s->fun || s->num_kind) return false;
    // A hoisted union is dispatched by class tag at run time; a class
    // without one (a tuple specializer: typing.NamedTuple's `Point`) leaves
    // its methods indistinguishable, which codegen refuses. Same test as
    // codegen's dispatch (repr.h), not a restatement of it.
    if (!cg_has_classtag(s)) return false;
    if (!classes.in(s)) classes.add(s);
  }
  if (classes.n < 2) return false;
  Vec<Sym *> common;
  common.add(classes[0]);
  user_ancestors(classes[0], common);
  for (int i = 1; i < classes.n && common.n; i++) {
    Vec<Sym *> mine;
    mine.add(classes[i]);
    user_ancestors(classes[i], mine);
    Vec<Sym *> keep;
    for (Sym *a : common) if (mine.in(a)) keep.add(a);
    common.move(keep);
  }
  return common.n > 0;
}

// pyc issues/225: the demand that a hoisted union cannot meet. A load whose
// receiver holds several record classes reads a field whose (non-method)
// type differs by class: no one read of a hoisted receiver can produce each
// class's own field, and codegen's layout check refuses it ('member width
// differs'). The receiver's formal must be split by class, so stage 0 does
// not hoist it. Computed once per pass, on the converged types.
static Vec<AVar *> correlated_receivers;
static std::unordered_set<void *> correlated_contours;  // theirs
static int correlated_receivers_pass = -1;
static AVar *receiver_formal(AVar *recv);
static bool receiver_reads_correlated_field(AVar *av) {
  if (correlated_receivers_pass != analysis_pass) {
    correlated_receivers.clear();
    correlated_contours.clear();
    correlated_receivers_pass = analysis_pass;
    // The union may form upstream: a caller that brings all of it passes
    // its own formal down (array's `__str__(self)` calls `_repr(self)`),
    // and splitting there cannot separate one edge carrying every class.
    // Walk back through every predecessor that brings the whole union and
    // exempt each formal reached.
    auto exempt = [&](AVar *obj) {
      Vec<CreationSet *> want;
      for (CreationSet *c : obj->out->sorted)
        if (c && c->sym && c->sym != sym_nil_type) want.add(c);
      AVar *rf = receiver_formal(obj);
      correlated_receivers.set_add(rf);
      Vec<AVar *> seen, fw;
      seen.set_add(rf);
      fw.add(rf);
      for (int k = 0; k < fw.n && k < 2000; k++) {
        AVar *f = fw.v[k];
        if (f != rf && f->var && f->var->is_formal && f->contour_is_entry_set) correlated_receivers.set_add(f);
        for (AVar *b : f->backward) {
          if (!b || !b->out) continue;
          bool all = true;
          for (CreationSet *c : want) if (!b->out->in(c)) { all = false; break; }
          if (all && seen.set_add(b)) fw.add(b);
        }
      }
    };
    for (EntrySet *es : fa->ess) {
      if (!es || !es->fun) continue;
      for (PNode *pn : es->fun->fa_all_PNodes) {
        if (!pn || !pn->prim || pn->prim->index != P_prim_period || pn->rvals.n < 4) continue;
        AVar *obj = make_AVar(pn->rvals[1], es);
        AVar *selector = make_AVar(pn->rvals[3], es);
        if (!obj->out || obj->out->n < 2 || !selector->out) continue;
        bool correlated = false;
        for (CreationSet *sel : selector->out->sorted) {
          if (!sel || !sel->sym) continue;
          cchar *symbol = sel->sym->name;
          if (!symbol) symbol = sel->sym->constant;
          if (!symbol) symbol = sel->sym->imm.v_string;
          if (!symbol) continue;
          AType *first = nullptr;
          bool have_first = false;
          for (CreationSet *ocs : obj->out->sorted) {
            if (!ocs || !ocs->sym || ocs->sym == sym_nil_type || ocs->sym->is_meta_type) continue;
            AVar *iv = ocs->var_map.get(symbol);
            AType *t = iv && iv->out ? type_diff(iv->out, fa->type_world.function_type) : nullptr;
            if (t && !t->n) t = nullptr;
            if (!iv) continue;  // a method found by dispatch, not a field
            if (!have_first) { first = t; have_first = true; }
            else if (t != first) { correlated = true; break; }
          }
          if (correlated) break;
        }
        if (correlated) exempt(obj);
      }
      // pyc issues/225: the method counterpart. A call dispatched on a
      // receiver of several classes, reaching methods whose results differ
      // by class, where the result is not itself a union the hoist could
      // dispatch on (tagged classes and None): pathlib's
      // `self.__pyc_class__()` returns each class's class object, which
      // carries no tag, so the call on it has no run-time arm.
      for (int mi = 0; mi < es->out_edge_map.n; mi++) {
        PNode *pn = es->out_edge_map.v[mi].key;
        Vec<AEdge *> *edges = es->out_edge_map.v[mi].value;
        if (!pn || !edges || edges->n < 2) continue;
        AType *first = nullptr;
        bool differ = false, undispatchable = false;
        for (AEdge *e : *edges) {
          if (!e || !e->to || !e->fun || !e->fun->rets.n || !es->out_edges.set_in(e)) continue;
          AVar *r = make_AVar(e->fun->rets[0], e->to);
          AType *t = r->out ? r->out->type : nullptr;
          if (!t || !t->n) continue;
          if (!first) first = t;
          else if (t != first) differ = true;
          for (CreationSet *c : t->sorted)
            if (c && c->sym && c->sym != sym_nil_type && !(c->sym->type_kind == Type_RECORD && cg_has_classtag(c->sym)))
              undispatchable = true;
        }
        if (!differ || !undispatchable) continue;
        // The receiver the call dispatched on: the call's own operand (a
        // send), or the value a bound method carries.
        Vec<AVar *> objs;
        if (pn->rvals.n >= 2) objs.add(make_AVar(pn->rvals[1], es));
        AVar *callee = pn->rvals.n ? make_AVar(pn->rvals[0], es) : nullptr;
        {
          Vec<AVar *> bound;  // ifa/221: a bound-site marker's receivers too
          bound_receivers(callee, es, bound);
          for (AVar *bv : bound) objs.set_add(bv);
        }
        for (AVar *o : objs)
          if (o && o->out && union_shares_user_ancestor(o->out)) exempt(o);
      }
    }
    for (AVar *a : correlated_receivers) if (a) correlated_contours.insert(a->contour);
  }
  // receiver_formal stays in av's contour, so where that has none of them
  // the walk (up to 200 steps, for every copy of a union) has no answer to find.
  if (!correlated_contours.count(av->contour)) return false;
  // The confluence may be a copy of the formal inside the contour (SSU
  // renames `a` at each definition): ask about the formal it comes from,
  // which is what the reads above recorded. Asked about the copy, the
  // exemption never matched (array's `_repr(a)`: `a.data` is an int list
  // for array and a float list for _floatarray, yet `a` stayed hoisted).
  return correlated_receivers.set_in(av) != nullptr || correlated_receivers.set_in(receiver_formal(av)) != nullptr;
}

static void collect_type_confluence(AVar *av, Vec<AVar *> &confluences) {
  dbg_dump_av(av);
  seed_probe(av);
  if (av->contour_is_entry_set && av->in && union_shares_user_ancestor(av->in->type) &&
      !receiver_reads_correlated_field(av)) {
    if (getenv("IFA_DBG_HOIST"))
    {
      fprintf(stderr, "[hoist] p=%d av=%d %s in %s es=%d :", analysis_pass, av->id,
              av->var && av->var->sym && av->var->sym->name ? av->var->sym->name : "(anon)",
              ((EntrySet *)av->contour)->fun->sym->name ? ((EntrySet *)av->contour)->fun->sym->name : "?",
              ((EntrySet *)av->contour)->id);
      for (CreationSet *c : av->in->type->sorted)
        if (c && c->sym) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
      fprintf(stderr, "\n");
    }
    return;
  }
  const bool keep_consts = av->var->sym->clone_for_constants || es_wants_constants_at(av);
  for (AVar *x : av->backward) if (x) {
    if (!x->out->type->n) continue;
    if (keep_consts) {
      if (type_diff(av->in, x->out) != fa->type_world.bottom_type) {
        confluences.set_add(av);
        break;
      }
    } else {
      if (x->out->type->n && type_diff(av->in->type, x->out->type) != fa->type_world.bottom_type) {
        confluences.set_add(av);
        break;
      }
    }
  }
  // ifa/157 probe: how much of the irrepresentability sitting in the
  // CONVERGED types does the edge-triggered test above not see? Counted
  // only; nothing is added to `confluences`.
  if (conflevel_probe() && av->in && atype_irrepresentable(av->in->type)) {
    if (confluences.set_in(av)) ++census.cl_flagged; else ++census.cl_unflagged;
  }
  // ifa/133: classify each confluence -- is the union it fires on one that
  // something could not PROCEED on (a demand), or merely one that exists
  // (a fact)? Buckets are disjoint and tested in that order.
  if (getenv("IFA_DBG_CONFKIND") && confluences.set_in(av)) {
    AType *t = av->in ? av->in->type : nullptr;
    int nsym = 0, nbasic = 0, nnonbasic = 0;
    Vec<Sym *> syms, basics;
    if (t) for (CreationSet *c : t->sorted) {
      if (!c || !c->sym) continue;
      if (c->sym == sym_nil_type) continue;
      syms.set_add(c->sym);
      if (Sym *b = to_basic_type(c->sym->type)) basics.set_add(b), ++nbasic;
      else ++nnonbasic;
    }
    nsym = syms.set_count();
    const int nb = basics.set_count();
    if (t && t->sorted.n < 2) ++census.ck_single;             // not even a union
    else if (nb >= 1 && nnonbasic > 0) ++census.ck_irrep;     // scalar + object: no representation
    else if (nb > 1) ++census.ck_irrep;                       // two distinct basics, e.g. {int64, str}
    else if (nsym <= 1) ++census.ck_samesym;                  // several CSs of ONE class
    else ++census.ck_repr;                                    // distinct classes, all pointer-shaped
  }
  dbg_confluence_probe(av, confluences.set_in(av) != 0);
}

static void collect_type_confluences(Vec<AVar *> &confluences) {
  confluences.clear();
  for (EntrySet *es : fa->ess) {
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *xav = make_AVar(v, es);
      for (AVar *av = xav; av; av = av->lvalue) {
        ++fa->examined_avar_count;  // issue 033 M4 probe
        collect_type_confluence(av, confluences);
      }
    }
  }
  for (CreationSet *cs : fa->css) {
    for (AVar *av : cs->vars) {
      ++fa->examined_avar_count;  // issue 033 M4 probe
      if (!av->contour_is_entry_set && av->contour != GLOBAL_CONTOUR) collect_type_confluence(av, confluences);
    }
    if (cs->added_element_var) collect_type_confluence(get_element_avar(cs), confluences);
  }
  confluences.set_to_vec();
  qsort_by_id(confluences);
  for (AVar *x : confluences) {
      cchar *contour_tag = x->contour_is_entry_set ? "ES" : "CS";
      cchar *role_tag = x->is_lvalue ? "lval" : (x->var->is_formal ? "formal" : "other");
      log(LOG_SPLITTING, "[confluence] av %d %s [%s/%s] ", x->id,
          x->var->sym->name ? x->var->sym->name : "(anon)", contour_tag, role_tag);
      for (CreationSet *cs : x->in->sorted) {
        if (cs->sym)
           log(LOG_SPLITTING, "%s ", cs->sym->name ? cs->sym->name : "");
        else
            log(LOG_SPLITTING, "(%d) ", cs->id);
      }
     log(LOG_SPLITTING, "\n");
  }
}


// Issue 035: canonical order for pending-map iteration. The map
// buckets by RAW pointers (PendingMapHash over fun/pnode/from), so
// form_Map order follows heap layout — and record_backedges CREATES
// AEdges in that order, making edge ids (the key every qsort_by_id
// canonicalization sorts on) run-dependent.
static int compar_pending_key(const void *a, const void *b) {
  AEdge *x = (*(MapElemAEdgeEntrySets **)a)->key, *y = (*(MapElemAEdgeEntrySets **)b)->key;
  int i = x->fun ? x->fun->id : 0, j = y->fun ? y->fun->id : 0;
  if (i != j) return i < j ? -1 : 1;
  i = x->pnode ? x->pnode->id : 0, j = y->pnode ? y->pnode->id : 0;
  if (i != j) return i < j ? -1 : 1;
  i = x->from ? x->from->id : 0, j = y->from ? y->from->id : 0;
  return (i > j) ? 1 : ((i < j) ? -1 : 0);
}

static void record_backedges(AEdge *e, EntrySet *es, PendingAEdgeEntrySetsMap &up_map) {
  Vec<MapElemAEdgeEntrySets *> elems;
  form_Map(MapElemAEdgeEntrySets, m, up_map) elems.add(m);
  if (elems.n > 1) qsort(elems.v, elems.n, sizeof(elems[0]), compar_pending_key);
  for (MapElemAEdgeEntrySets *m : elems) {
    // ifa/issues/099: an inherited entry that is ABOUT the split product
    // (its key is being re-homed from `es` onto `e->to`, or already names
    // `e->to`) must have its VALUE re-homed with its key. The key was
    // rewritten `es` -> `e->to` here and the value was not, so a recorded
    // route pointing at `es` survived into the product's own map as "a
    // recursive call from `e->to` may go back to `es`" -- precisely the
    // binding this split exists to undo. check_split then vetoes only the
    // contour it is detaching from on THIS pass, so once the two contours
    // each hold a route to the other, the veto leaves exactly the one
    // just vacated and the edge swaps contours every pass, forever, with
    // nothing growing (bh: 10 edges over two contour pairs; pylife: ONE
    // edge; linalg: one). Entries about OTHER contours are left alone --
    // this split only re-homes its own group, `es` still exists and may
    // still hold unrelated edges, so redirecting their routes would
    // over-reach.
    bool about_product = m->key->from == es || m->key->from == e->to;
    Vec<EntrySet *> rehomed;
    Vec<EntrySet *> *value = m->value;
    if (about_product) {
      for (EntrySet *v : *m->value) if (v) rehomed.set_add(v == es ? e->to : v);
      value = &rehomed;
    }
    if (m->key->from == es)
      map_set_add(e->to->pending_es_backedge_map, new_AEdge(m->key->fun, m->key->pnode, e->to), value);
    else
      map_set_add(e->to->pending_es_backedge_map, m->key, value);
  }
  Vec<AEdge *> *backedges = &es->backedges;
  if (es->split) backedges = &es->split->backedges;
  for (AEdge *ee : *backedges) {
    if (ee->from == es)
      map_set_add(e->to->pending_es_backedge_map, new_AEdge(ee->fun, ee->pnode, e->to), e->to);
    else
      map_set_add(e->to->pending_es_backedge_map, e, e->to);
  }
}

typedef MapElem<MPosition *, AType *> MapElemMPositionAType;

static EntrySet *find_or_make_filtered_entry_set(EntrySet *orig_es, Map<MPosition *, AType *> &filters) {
  Fun *f = orig_es->fun;
  EntrySet *res = nullptr;
  // Reuse a contour whose filters do not contradict these. Requiring them
  // to MATCH looked like it would stop a recursive `<tuple_cmp>` merging its
  // outer and inner invocations; measured, it changed nothing, and the
  // switch for it (PYC_FILTEREQ) was deleted (ifa/148, ifa/146).
  for (EntrySet *es : f->ess)
    if (!es->filters.some_disjunction(filters)) {
      res = es;
      break;
    }
  if (!res) {
    res = new EntrySet(f);
    f->ess.add(res);
    res->filters.copy(filters);
    res->split = orig_es;
  }
  // Issue 033 stage A (record-only): ledger each filter entry that
  // narrows orig_es. A hit means an earlier pass already split this
  // fun at this position for this partition — the splitter is
  // redoing work on a re-derived flow state.
  form_MPositionAType(x, filters) {
    if (!x->key || !x->value) continue;
    if (orig_es->filters.get(x->key) == x->value) continue;
    SplitDecision *d = fa->ledger_find(f, cur_split_stage, x->key, x->value);
    if (!d)
      fa->ledger_add(f, cur_split_stage, x->key, x->value, res);
    else if (d->pass_made != analysis_pass) {  // intra-pass repeats aren't re-derivation
      ++fa->dup_split_attempts;
      ++fa->rederive_churn;  // re-derived a filter the ledger already had
      if (getenv("IFA_DBG_INCOMPAT"))
        fprintf(stderr, "REDERIVE p=%d FILTER fun=%s#%d es=%d pos=%p part=%d/%d first_pass=%d\n", analysis_pass,
                f->sym->name ? f->sym->name : "?", f->sym->id, orig_es->id, (void *)x->key, x->value->sorted.n,
                x->value->n, d->pass_made);
      log(LOG_SPLITTING, "[ledger] DUP filtered fun %s %d stage %d pos %p part %p/%d (first pass %d, product %d)\n",
          f->sym->name ? f->sym->name : "", f->sym->id, cur_split_stage, (void *)x->key, (void *)x->value,
          x->value->sorted.n, d->pass_made, d->product ? d->product->id : -1);
    }
  }
  return res;
}


// ifa/157: SLOT HOMOGENEITY IS A REPRESENTATION PROPERTY, LIKE ARITY.
//
// shedskin has TWO tuple types and pyc has one. `tuple<__ss_int>` is
// homogeneous -- arity-free, element type `int`, indexable by a variable;
// `tuple2<str *, tuple<...> *>` is heterogeneous -- distinct slots, indexed by
// a constant. They are different C++ types there, so `__getitem__` is a
// different instantiation for each and one can never serve both. Verified by
// running shedskin on `sudoku5`.
//
// pyc has one `sym_tuple`, so every tuple dispatches to the same
// `tuple.__getitem__`, and on `sudoku5` that contour's receiver unions
// FOURTEEN tuple CreationSets of both shapes -- indexing returns the union of
// every slot of all fourteen, which is where `{int64, str}` is born.
//
// This is CLAUDE.md's licensed third category, not provenance and not boxing:
// "what the target language can REPRESENT (arity, member width, None in a
// union)". pyc already separates tuples by ARITY (ifa/132); homogeneity
// decides the same layout question (`tuple_able` -> RECORD vs "unknown arity,
// known element type" LIST), is a function of the deduced types, and is what
// shedskin keys on. The only difference is that pyc computes it in clone.cc,
// AFTER the analysis, far too late to keep the contours apart.
// Two record-shaped CreationSets have the same slot signature when they have
// the same arity and each slot's converged AType is identical. ATypes are
// hash-consed for the life of the FA, so pointer equality is the comparison
// (the same property `es->type_key` relies on).
static bool cs_slot_sig_equal(CreationSet *a, CreationSet *b) {
  if (!a || !b) return false;
  if (a->vars.n != b->vars.n) return false;
  for (int i = 0; i < a->vars.n; i++) {
    AVar *x = a->vars.v[i], *y = b->vars.v[i];
    if (!x || !y || !x->out || !y->out) return false;
    if (x->out->type != y->out->type) return false;
  }
  return true;
}



// issues/196: the untagged backtrack's per-receiver split (closed/224) gives
// every receiver CreationSet its own part in one step, not ifa/146's
// first-vs-rest; set only around that call. The demand names each part: each
// receiver CreationSet carries a value type the dispatch cannot take with the
// others. First-vs-rest left a "rest" contour still shared by several of them,
// and a copy made there (the synthesized `__deepcopy__`) carried their union
// into the next split, which made a fresh copy again: an oscillation on the
// ast deepcopy repros. Measured: corpus `check` A/B identical apart from
// softrender (-1 warning, -1 EntrySet); shedskin's ungated run 903 -> 44
// errors.
static bool split_edges_one_step = false;
// pyc issues/226: when set, split_edges gives each of these CreationSets its
// own part and puts every other CreationSet of the formal in one rest part.
// The untagged backtrack sets it for a formal of several classes where the
// demand's feeders are several CreationSets of ONE of them (a Constant read
// over everything ast.walk yields): the demand decides WHETHER, the feeders
// WHICH parts, and the rest stays together (hoisted, as stage 0 left it).
static Vec<CreationSet *> *split_edges_named = nullptr;

[[nodiscard]] static int split_edges(AVar *av, int fsetters, int fmark) {
  int again = 0;
  const int aes_before = fa->all_entry_sets.n;
  EntrySet *es = (EntrySet *)av->contour;
  Vec<AEdge *> all_edges;
  for (AEdge *ee : es->edges) if (ee) all_edges.add(ee);
  qsort_by_id(all_edges);
  Vec<AEdge *> snap_e;
  Vec<EntrySet *> snap_to;
  if (html_telemetry_on()) {
    for (AEdge *ee : all_edges) if (ee) { snap_e.add(ee); snap_to.add(ee->to); }
  }
  MPosition *p = nullptr;
  form_MPositionAVar(x, es->args) {
    if (x->value == av) {
      p = x->key;
      break;
    }
  }
  // ifa/issues/109: the caller may hand us an AVar that is no longer at
  // an argument position of `es` -- split_for_per_cs_method_receivers
  // walks positional_arg_positions and can split earlier positions in the
  // same pass, which rewrites es->args underneath the later ones. That is
  // "nothing to split here", not a broken invariant, so skip rather than
  // assert. (Before the receiver fan was widened to same-class container
  // receivers this was unreachable, which is why it was an assert.)
  if (!p) return 0;
  Map<CreationSet *, EntrySet *> cs_es_map;
  // ifa/148: ONE CONTOUR PER CreationSet IS THE FAN.
  //
  // This loop is stage 5's action, and its partition size is the number of
  // CreationSets in the receiver's type -- ifa/144's signature verbatim,
  // and exactly what ifa/146 E deleted from the CARTESIAN_PRODUCT
  // splitter. It survived here because stage 5 is starved (ifa/148), so
  // nobody looked.
  //
  // What it costs, measured on `sudoku5` at the flag arm with the
  // starvation removed: stage 5 fans two
  // `__getitem__` formals spanning 5 CreationSets into 5 contours, and the
  // next pass goes from 361 confluences / 108 violations to 1039 / 1216.
  // Five splits, a tenfold violation explosion. That is why un-starving
  // stage 5 "costs 16 suite tests" -- not the gate, the action.
  //
  // The bound is the one ifa/133's ES-block split and ifa/146 E both use:
  // TWO groups. Separate the first CreationSet from the rest, let the
  // analysis re-derive, and if the demand survives, split again next pass.
  // Partition size is 2 by construction and cannot track the CreationSet
  // count.
  Vec<CreationSet *> &rcs = av->out->type->sorted;
  // ifa/157: SLOT HOMOGENEITY AND SLOT SIGNATURE, BOTH BUILT, BOTH DEAD AS
  // SPLITTING KEYS. Both were PYC_SPLITHOMO, deleted (ifa/146); this is the
  // record.
  //
  // The goal was shedskin's distinction: `tuple<__ss_int>` (homogeneous,
  // element-typed, variable-indexable) versus `tuple2<str *, tuple<...> *>`
  // (heterogeneous, constant-indexable). Different C++ types there, so
  // `__getitem__` is a different instantiation for each. pyc has one
  // `sym_tuple`, so on `sudoku5` ONE `tuple.__getitem__` contour has a receiver
  // spanning 23 CreationSets of both shapes and indexing returns the union of
  // every slot of all of them -- where `{int64, str}` is born.
  //
  // Attempt 1, homogeneity as a two-group key: measured `homo=2 hetero=21`.
  // Lumping 21 different slot signatures together leaves the union
  // irrepresentable, so the contour re-demands every pass -- stall guard at
  // p=4. Too coarse, exactly as the issue's stop condition predicted.
  //
  // Attempt 2, the slot-type SIGNATURE (arity plus each slot's converged
  // AType, pointer-compared since ATypes are hash-consed). As a CLASSIFIER it
  // is right and matches shedskin: 23 CreationSets collapse to 5 signatures,
  // 7 to 3. As a SPLITTING key it does not terminate.
  //
  // The reason is worth keeping, because it is why arity works and this does
  // not. **Arity is structural: splitting a contour does not change it.** A
  // slot-type signature is derived from the very types the split perturbs, so
  // the key reads one signature, splits, the types move, the signature changes,
  // and it splits again -- a key that is not a fixed point of its own decision.
  // Any future attempt has to make the distinction at the ALLOCATION SITE, from
  // the literal's shape, the way `static_arity` is recorded in `make_kind` --
  // not from converged types at split time.
  // DECLINE when the receiver's CreationSets are identical BY TYPE: one
  // class, one arity, and every slot the same constant-stripped type. They
  // then differ only in which constants their slots hold (or in identity),
  // so a per-CreationSet split separates nothing a type names and nothing
  // the runtime can tell apart -- they share one C layout and carry no tag.
  // Measured on tests/test_heapq once `tuple.__getitem__`'s key lost its
  // annotation (ifa/134): three `(prio, name)` literals fanned `item[1]`
  // across three contours, each folding slot 1 to its own string; the call
  // site can name only one clone, so every item printed "medium". The union
  // those receivers produce comes from a merged KEY, and CONST_DEMAND
  // splits that once this stage stays quiet. Only a decline: nothing here
  // splits on the signature, so ifa/157's non-terminating signature key is
  // not reintroduced.
  if (rcs.n > 1) {
    bool same = true;
    CreationSet *c0 = rcs.v[0];
    for (CreationSet *c : rcs)
      if (!c || !c0 || c->sym != c0->sym || !c->vars.n || !cs_slot_sig_equal(c0, c)) { same = false; break; }
    if (same) {
      if (getenv("IFA_DBG_SPLITEDGES"))
        fprintf(stderr, "[splitedges] p=%d es=%d fun=%s recv spans=%d DECLINED (identical by type)\n",
                analysis_pass, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
                rcs.n);
      return 0;
    }
    // ifa/206 / ifa/121: on a non-receiver formal of a method, splitting a
    // single call edge across same-class clones (e.g. V_int vs V_float) creates
    // two versions of the method for one receiver object, which the object's
    // method slot cannot dispatch between. Declining lets decide_entry_set_split
    // still separate distinct call sites, while a single union-passing site keeps
    // the union on the non-receiver formal so codegen emits a tag-checked read.
    if (es->fun && es->fun->sym && es->fun->sym->has.n > 1 && es->fun->sym->has[1]->must_specialize &&
        p->pos.n == 1 && (int)Position2int(p->pos[0]) > 2) {
      bool same_sym = true;
      for (CreationSet *c : rcs)
        if (!c || !c0 || c->sym != c0->sym) { same_sym = false; break; }
      if (same_sym) return 0;
    }
  }
  // ifa/178: None is a part of its own only when something DISTINGUISHES
  // it -- an edge that brings `{None}` alone (a real confluence: `{list}`
  // vs `{None}` on different edges), or a num_kind scalar beside it
  // (`{None, int}` is not representable unboxed, issue 060). Otherwise
  // every edge that carries None carries it WITH the pointers: the union
  // is a nullable pointer, not two values to keep apart, so None rides in
  // each pointer part's filter instead of being fanned off -- which made a
  // `{None}`-only contour where every dereference is bottom (fysphun's
  // `twopoint(p2={None})`).
  CreationSet *nil_cs = nullptr;
  bool scalar = false;
  for (CreationSet *cs : rcs) if (cs && cs->sym) {
    if (cs->sym->type == sym_nil_type) nil_cs = cs;
    else if (cs->sym->type && cs->sym->type->num_kind) scalar = true;
  }
  bool nil_rides = false;
  if (nil_cs && !scalar && rcs.n > 1) {
    nil_rides = true;
    for (AEdge *ee : all_edges) if (ee) {
      AVar *a = ee->args.get(p);
      if (!a || !a->out || !a->out->type) continue;
      bool only_nil = a->out->type->sorted.n > 0;
      for (CreationSet *c : a->out->type->sorted)
        if (c && c->sym && c->sym->type != sym_nil_type) { only_nil = false; break; }
      if (only_nil) { nil_rides = false; break; }
    }
  }
  // ifa/146: TWO groups at most, never one per CreationSet. A fan's partition
  // size is the receiver's CreationSet count -- ifa/144's signature, and what
  // ifa/146 E deleted from CARTESIAN_PRODUCT. It survived here only because
  // stage 5 was starved (ifa/148). Separate minimally and re-derive, as
  // ifa/133's ES-block split does: the first part keeps its own contour and
  // the rest share one; if they still conflict, the next pass asks again.
  // A riding None goes in both parts' filters, as in the fan it replaces.
  Vec<CreationSet *> parts;
  for (CreationSet *cs : av->out->type->sorted)
    if (cs && !(nil_rides && cs == nil_cs)) parts.add(cs);
  //
  // Measured 2026-10-13, one binary, corpus `check -R` A/B against the fan
  // (check__default__9f6150ae+aa1a63cd vs check__PYC_SPLITEDGESFAN_1__...):
  // verdicts and warnings identical on all 77 programs, contours equal
  // (EntrySets 28,919 -> 28,921, CreationSets 112,539 -> 112,538). It needs
  // the futile-attempt count in split_for_violations: richards takes three
  // two-group attempts where the fan took one.
  // pyc issues/225: a computed-name demand partitions this formal by class,
  // in one step, into each class's own contour (class_home), which every
  // other edge into the function is routed to as well. None is a class part
  // of its own here, never riding in the others: it has its own name.
  bool by_class = false;
  if (class_partition_at(es->fun, p)) {
    Vec<Sym *> classes;
    for (CreationSet *cs : av->out->type->sorted)
      if (cs && cs->sym && !classes.in(cs->sym)) classes.add(cs->sym);
    if (classes.n >= 2) {
      by_class = true;
      nil_rides = false;
      for (CreationSet *cs : av->out->type->sorted)
        if (cs && cs->sym) cs_es_map.put(cs, class_home(es->fun, p, cs, nullptr, &es->filters, es));
      if (getenv("IFA_DBG_SPLITEDGES"))
        fprintf(stderr, "[splitedges] p=%d es=%d fun=%s recv spans=%d -> %d class part(s) (computed name)\n",
                analysis_pass, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
                rcs.n, classes.n);
    }
  }
  if (by_class) {
  } else if (split_edges_named) {
    Vec<CreationSet *> rest;
    for (CreationSet *cs : parts)
      if (!split_edges_named->set_in(cs)) rest.add(cs);
    if (nil_rides) rest.add(nil_cs);
    EntrySet *rest_es = nullptr;
    if (rest.n) {
      Map<MPosition *, AType *> fr;
      fr.copy(es->filters);
      fr.put(p, make_AType(rest));
      rest_es = find_or_make_filtered_entry_set(es, fr);
    }
    int own = 0;
    for (CreationSet *cs : parts) {
      if (!split_edges_named->set_in(cs)) {
        cs_es_map.put(cs, rest_es);
        continue;
      }
      Vec<CreationSet *> part;
      part.add(cs);
      if (nil_rides) part.add(nil_cs);
      Map<MPosition *, AType *> f;
      f.copy(es->filters);
      f.put(p, make_AType(part));
      cs_es_map.put(cs, find_or_make_filtered_entry_set(es, f));
      ++own;
    }
    if (nil_rides && rest_es) cs_es_map.put(nil_cs, rest_es);
    if (getenv("IFA_DBG_SPLITEDGES"))
      fprintf(stderr, "[splitedges] p=%d es=%d fun=%s recv spans=%d -> %d named part(s) + rest of %d\n",
              analysis_pass, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
              rcs.n, own, rest.n);
  } else if (parts.n > 2 && !split_edges_one_step) {
    Vec<CreationSet *> g0, g1;
    g0.add(parts.v[0]);
    for (int i = 1; i < parts.n; i++) g1.add(parts.v[i]);
    if (nil_rides) {
      g0.add(nil_cs);
      g1.add(nil_cs);
    }
    Map<MPosition *, AType *> fa0, fa1;
    fa0.copy(es->filters);
    fa0.put(p, make_AType(g0));
    fa1.copy(es->filters);
    fa1.put(p, make_AType(g1));
    EntrySet *tes0 = find_or_make_filtered_entry_set(es, fa0);
    EntrySet *tes1 = find_or_make_filtered_entry_set(es, fa1);
    cs_es_map.put(parts.v[0], tes0);
    for (int i = 1; i < parts.n; i++) cs_es_map.put(parts.v[i], tes1);
    if (getenv("IFA_DBG_SPLITEDGES"))
      fprintf(stderr, "[splitedges] p=%d es=%d fun=%s recv spans=%d -> 2 group(s)%s\n", analysis_pass, es->id,
              (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", rcs.n,
              nil_rides ? " (None rides in both)" : "");
  } else {
    for (CreationSet *cs : av->out->type->sorted) {
      if (nil_rides && cs == nil_cs) continue;
      Map<MPosition *, AType *> filters;
      filters.copy(es->filters);
      if (nil_rides) {
        Vec<CreationSet *> part;
        part.add(cs);
        part.add(nil_cs);
        filters.put(p, make_AType(part));
      } else
        filters.put(p, make_AType(cs));
      EntrySet *tes = find_or_make_filtered_entry_set(es, filters);
      cs_es_map.put(cs, tes);
    }
    if (nil_rides && getenv("IFA_DBG_SPLITEDGES"))
      fprintf(stderr, "[splitedges] p=%d es=%d fun=%s None rides in %d pointer part(s)\n", analysis_pass, es->id,
              (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", rcs.n - 1);
  }
  // Re-pointing an edge at a different ES must go through the full
  // re-entry recipe apply_entry_set_split uses (null `to`, clear the
  // stale per-edge filtered_args whose AVars are contoured on the
  // OLD to, remove the edge from the old ES's edge set, then
  // set_entry_set) — NOT a bare `ee->to = tes` assignment. The
  // find_or_make_filtered_entry_set products routed into here are
  // BARE EntrySets (filters + split lineage only; no display, args,
  // or rets — set_entry_set is the only thing that populates those),
  // and analyze_edge's make_entry_set early-returns on a non-null
  // e->to, so nothing downstream ever repairs one. A direct
  // assignment therefore ships analyze_edge an ES whose empty
  // display/rets it indexes blindly: make_AVar(formal, es) reads
  // es->display[depth-1] out of bounds and derefs the garbage as a
  // contour (the pystone/tictactoe/amaze/othello/score4/voronoi2
  // SIGSEGV family, pyc issue 025), and guarding just that moves the
  // crash to the rets[i] flow below it.
  // The display no longer gates this route: it is built for make_AVar's
  // enclosing-scope resolution, not used as contour identity, so an edge
  // whose lexical display differs from the product's is routed into the
  // product anyway (it keeps the display its first edge stamped).
  auto resolve_target = [&](AEdge *ee, CreationSet *cs) -> EntrySet * { return cs_es_map.get(cs); };
  // Re-pointing an edge at a different ES must go through the full
  // re-entry recipe apply_entry_set_split uses (null `to`, clear the
  // stale per-edge filtered_args whose AVars are contoured on the
  // OLD to, remove the edge from the old ES's edge set, then
  // set_entry_set) — NOT a bare `ee->to = tes` assignment. The
  // find_or_make_filtered_entry_set products routed into here are
  // BARE EntrySets (filters + split lineage only; no display, args,
  // or rets — set_entry_set is the only thing that populates those),
  // and analyze_edge's make_entry_set early-returns on a non-null
  // e->to, so nothing downstream ever repairs one. A direct
  // assignment therefore ships analyze_edge an ES whose empty
  // display/rets it indexes blindly: make_AVar(formal, es) reads
  // es->display[depth-1] out of bounds and derefs the garbage as a
  // contour (the pystone/tictactoe/amaze/othello/score4/voronoi2
  // SIGSEGV family, pyc issue 025), and guarding just that moves the
  // crash to the rets[i] flow below it.
  auto redispatch = [](AEdge *ee, EntrySet *tes) {
    if (!tes || ee->to == tes) return;
    // ifa/issues/074: identify the single edge that TYPE_CONFLUENCE
    // redispatches every pass once contour counts have gone flat --
    // assignment churn, as distinct from growth. Probe-only.
    if (getenv("IFA_DBG_CHURN"))
      fprintf(stderr, "[churn] p=%d stage=%d fun=%s edge=%p from_es=%d to_es=%d -> %d\n", analysis_pass,
              cur_split_stage, ee->match && ee->match->fun && ee->match->fun->sym->name ? ee->match->fun->sym->name : "?",
              (void *)ee, ee->from ? ee->from->id : -1, ee->to ? ee->to->id : -1, tes->id);
    if (ee->to) ee->to->edges.del(ee);
    ee->to = 0;
    if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_detach[cur_split_stage];
    ee->filtered_args.clear();
    set_entry_set(ee, tes);
  };
  for (AEdge *ee : all_edges) if (ee) {
    AVar *earg = es->args.get(p);
    EntrySet *old = ee->to;
    // Probe with the constant-stripped type view throughout:
    // cs_es_map is keyed by av->out->type CSs, but a raw
    // single-element out can be a CONSTANT CS ("3" rather than
    // int64), whose map lookup misses and used to null ee->to
    // (survey B5). An empty type view (e.g. pure-nil out) leaves
    // the edge untouched, as before.
    AType *ety = earg->out->type;
    // Issue 034 family (sudoku5): every product ES this edge would be
    // routed or COPIED into must be display-compatible, or the
    // set_entry_set -> update_display these paths call asserts.
    // resolve_target either returns a display-compatible target (the
    // shared one, or -- CSM only -- a per-display sibling) or null; a
    // null anywhere means leave the WHOLE edge on its current contour
    // (sound -- a later pass re-decides it against settled state)
    // rather than mis-stamping a shared product's display. The copies
    // share ee->from, so the original edge's display gates them all.
    bool all_compat = true;
    Vec<EntrySet *> targets;
    for (int i = 0; i < ety->sorted.n; i++) {
      CreationSet *c = ety->sorted[i];
      // A None riding in the pointer parts (above) has no part of its own.
      if (c && c->sym && c->sym->type == sym_nil_type && !cs_es_map.get(c)) {
        bool rides = false;
        for (CreationSet *o : ety->sorted) if (o && o != c && cs_es_map.get(o)) { rides = true; break; }
        if (rides) continue;
      }
      EntrySet *tes = resolve_target(ee, c);
      if (!tes) {
        all_compat = false;
        break;
      }
      if (!targets.in(tes)) targets.add(tes);
    }
    if (!all_compat || !targets.n) continue;
    if (targets.n == 1)
      redispatch(ee, targets.v[0]);
    else {
      for (int i = 0; i < targets.n; i++) {
        if (!i)
          redispatch(ee, targets[i]);
        else {
          ee = copy_AEdge(ee, targets[i]);
          // A copy is part of the partition too: record it as an edge that
          // moved from the original's pre-split contour.
          if (html_telemetry_on()) { snap_e.add(ee); snap_to.add(old); }
        }
      }
    }
    if (ee->to != old) {
      again = 1;
      // ifa/issues/076: was missing a %d for `ee->to->id` (6 args,
      // 5 placeholders) -- vfprintf silently drops the trailing arg,
      // so this printed `old->id` (the PRE-redispatch target) as the
      // "-> N" value, never the actual new target. Traces read against
      // this line before the fix (issue 076's own investigation
      // included) had the redispatch destination backwards.
      log(LOG_SPLITTING, "DISPATCH ES %d:%d, %s %d, %d -> %d\n", ee->from->id, ee->pnode->lvals[0]->sym->id,
          es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id, old ? old->id : -1, ee->to->id);
    }
  }
  if (again && html_telemetry_on()) {
    cchar *sk = cur_split_subkind
                    ? cur_split_subkind
                    : (cur_split_stage == (int)FAPassStage::PER_CS_RECEIVER
                           ? "PER_CS_RECEIVER"
                           : (cur_split_stage == (int)FAPassStage::CSM_ELEMENT_CS ? "CSM_ELEMENT_CS" : "SPLIT_EDGES_DYNAMIC"));
    html_record_es_split(fa, cur_split_stage, sk, es, av, p, fsetters, fmark, snap_e, snap_to, aes_before,
                         cur_split_demand_cs, cur_split_viol, cur_split_note);
  }
  return again;
}

// Issue 033 stage C: nested-function contours are additionally
// keyed by their lexical display, which the (position, partition)
// filters key does not capture. Before routing a group into a
// product ES, verify the whole group implies one display and that
// it matches what the product already has — the exact invariant
// update_display asserts (entries the product lacks are extended
// from the first routed edge, so only existing entries constrain).
// Issue 033 stage C: the group's full type signature — the union
// (constant-stripped) of the group's argument types at EVERY
// positional arg, plus each ret's lvalue type — hashed over
// canonical AType pointers. Type-value group compatibility is
// type-equality per position and per ret, so this is exactly what
// identifies "the same grouping decision" across passes; keying on
// one position alone merged distinct groups (int/float results
// were mistyped in builtins_batch).
// Returns 0 when the group has NO STABLE IDENTITY — callers must
// then neither route nor record. Two soundness rules, both learned
// from builtins_batch (three __str__ call sites' groups from
// passes 0/1/2 funneled into one product that pass 3 then had to
// split apart, do=2/3 — the int/float sum poisoning):
//  - mirror edge_type_compatible_with_edge EXACTLY: it compares
//    per-edge FILTER-INTERSECTED types, so the key must too, or
//    groups the predicate distinguishes (same raw types, different
//    match filters) collide;
//  - the predicate treats an EMPTY intersected type as compatible
//    with anything (a wildcard). A wildcard cannot be represented
//    in a snapshot key — an edge whose types haven't arrived yet
//    would match any recorded partition — so such groups are
//    unroutable this pass.



static uint group_signature(Vec<AEdge *> &these_edges, Fun *f) {
  uint h = 0;
  int i = 0;
  for (MPosition *p : f->positional_arg_positions) {
    AType *t = fa->type_world.bottom_type;
    for (AEdge *x : these_edges) {
      AVar *a = x->args.get(p);
      if (!a) continue;
      AType *flt = x->match->formal_filters.get(p);
      AType *et = flt ? type_intersection(a->out->type, flt) : a->out->type;
      if (!et->n) return 0;  // wildcard: no identity yet
      t = type_union(t, et);
    }
    h += (uint)(uintptr_t)t * open_hash_primes[i++ % 256];
  }
  // The RETURN term. It makes this signature depend on which contour the
  // group is currently routed to, which looked like the cause of linalg's
  // __deepcopy__ ledger cycle (ifa/101). Dropping it (PYC_GSIGRET=0)
  // measured exactly inert on go, linalg, plcfrs and sudoku5, so the cycle
  // is in the argument term; the switch was deleted (ifa/146).
  int nrets = these_edges[0]->rets.n;
  for (int r = 0; r < nrets; r++) {
    AType *t = fa->type_world.bottom_type;
    for (AEdge *x : these_edges)
      if (r < x->rets.n && x->rets[r]->lvalue) {
        AType *rt = x->rets[r]->lvalue->out->type;
        if (!rt->n) return 0;  // wildcard: no identity yet
        t = type_union(t, rt);
      }
    h += (uint)(uintptr_t)t * open_hash_primes[i++ % 256];
  }
  return h ? h : 1;  // 0 is reserved for "no identity" / filtered-path keys
}

// issue 074 Stage 4 / 073: the highest display slot index [0, nd) this
// fun's body actually consumes for free-variable resolution in make_AVar
// -- i.e. it references a Var at nesting_depth k+1 owned by a proper
// ancestor scope (k+1 <= nd). Slots above this are INERT: build_display
// still fills them, but make_AVar never reads them, so two contours that
// differ ONLY in an inert slot are the same contour for correctness.
// This is 064's "phantom method display": a Python method's slots >= 1
// are inert because captures are lowered to explicit closure classes
// (maybe_synthesize_closure_pyda), so only display[0] (the module
// singleton) is ever consumed. Genuine V nested functions / issue-001
// synthesized closure carriers reference an ancestor free var and so
// keep a live slot >= 1 -- for them the enforcement below is unchanged.
// -1 = no slot consumed. Cached; dynamic fa_all_Vars additions are own
// locals (nd == f->nd+1), which never lower this bound.

// issue 074 Stage 4: enable the display-demotion (ROUTE across inert
// display slots + non-asserting inert slots in update_display). Behind a
// flag for the prototype/measurement.

















// ifa/issues/101: detect and break 2-cycles in the ES split ledger.
//
// DEFAULT 1 since ifa/issues/055. Without it the ledger can hold the
// same group signature twice with each EntrySet recorded as the other's
// product, so "route this group to its durable home" says 147 -> 223
// AND 223 -> 147 -- a cycle by construction. One edge then ping-pongs
// between the two forever, and because apply_entry_set_split sets
// `split = 1` on edge RE-POINTING rather than on creating a contour,
// split_ess_for_type reports progress every pass while creating
// nothing. Measured on tests/dict_pair_swap_setdiff_nonconvergence.py:
// ess and css pinned at 189/806 from pass 24 to the cap, confluences
// pinned at 104, d_ess = d_css = 0, and the analysis never converges.
//
// That churn also STARVES every later stage, since they all sit behind
// `if (!analyze_again)` -- which is why the setter back-flow that would
// split the dict never ran (zero setters existed program-wide).
//
//   repro      51 passes CONVERGED=0 -> 32 passes CONVERGED=1, 0 viol
//   suite      297 passed/14 known   -> 298 passed/0 failed/13 known
//   corpus     67 of 77 compile either way, program for program, and
//              sunfish improves (400s timeout -> clean failure)
//   plcfrs     still does not converge; passes 45 -> 36 but violations
//              2451 -> 5353 and ess 850 -> 1524
// ifa/issues/055: can `from` reach `to` through the recorded route
// relation? Used to refuse a route that would close a cycle of any
// length -- the general form of route_last's A<->B check.
static bool route_reaches(EntrySet *from, EntrySet *to, Vec<EntrySet *> &path, Vec<EntrySet *> &seen) {
  if (!from) return false;
  if (from == to) { path.add(from); return true; }
  if (!seen.set_add(from)) return false;
  Vec<EntrySet *> *adj = fa->route_adj.get(from);
  if (adj)
    for (EntrySet *n : *adj)
      if (n && route_reaches(n, to, path, seen)) { path.add(from); return true; }
  return false;
}











// Issue 033 M2b: decide-then-apply. The grouping DECISION (which
// edges of an EntrySet partition away from it, and into which
// groups) is computed by decide_entry_set_split against an
// unmutated graph and carried in this record; the graph MUTATION
// (detaching the groups, parking or ledger-routing them) happens
// in apply_entry_set_split. For the legacy callers (stages 2-5,
// which still decide-and-apply per AVar in sequence) the two run
// back-to-back inside split_entry_set, byte-equivalent to the old
// interleaved shape; stage 1 (split_ess_for_type, non-dynamic)
// decides ALL its confluences against the same converged snapshot
// before applying any of them, which removes the intra-stage
// order dependence (the 009/021 family) structurally instead of
// by qsort suppression.
struct ESSplitDecision : public gc {
  AVar *av = nullptr;
  EntrySet *es = nullptr;
  MPosition *avpos = nullptr;
  int fsetters = 0, fmark = 0;
  // Every edge considered (for the pending-backedge-map rebuild at
  // apply time — the map merges each edge's from-side pending map,
  // which intra-stage applications don't mutate).
  Vec<AEdge *> all_edges;
  // The groups to detach, in decision order. The "remainder stays"
  // rule is already folded in: when stay_edges was empty, the last
  // group is dropped here (it keeps the original ES as its home),
  // matching the old loop's single-group-exhausted short-circuit.
  Vec<Vec<AEdge *> *> groups;
  // Issue 074 Stage 1: the type-compatible "stay" set (edges that keep
  // es). Carried so the self-product complement eviction can re-home it.
  Vec<AEdge *> stay_edges;
  // Whether the groups differ in ARGUMENT TYPES. False for a partition
  // named by something types cannot see (ESBLOCK's creation points): its
  // groups are type-identical by construction, so HARDREUSE's
  // route-by-type-key would bind a peeled group straight into its
  // type-identical sibling -- see apply_entry_set_split.
  bool type_only = true;
};

static cchar *dec_why = "?";  // ifa/133 probe: which decline path fired
static int csjoinsplit_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CSJOINSPLIT"); e = v ? atoi(v) : 1; }
  return e;
}
// A violation's backward reach as a JOINSPLIT demand (ifa/176's rule, for
// constant-split contours: langwb's Calc units). PYC_JOINVIOL=0 turns it off.
static int joinviol_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_JOINVIOL"); e = v ? atoi(v) : 1; }
  return e;
}
static int recgate_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_RECGATE"); e = v ? atoi(v) : 1; }
  return e;
}

static ESSplitDecision *decide_entry_set_split(AVar *av, int fsetters, int fmark) {
  EntrySet *es = (EntrySet *)av->contour;
  dec_why = "?";
  if (es->split) {
    dec_why = "es_split";
    log(LOG_SPLITTING, "[ses] av %d es %d short-circuit: es->split set\n", av->id, es->id);
    return nullptr;
  }
  // Issue 033 stage A: the confluence position driving this split
  // (same lookup split_edges does). Return-value confluences have
  // no argument position and are not ledgered yet.
  MPosition *avpos = nullptr;
  form_MPositionAVar(x, es->args) {
    if (x->value == av) {
      avpos = x->key;
      break;
    }
  }
  Vec<AEdge *> all_edges, do_edges, stay_edges;
  for (AEdge *ee : es->edges) if (ee) if (ee->args.n) all_edges.add(ee);
  qsort_by_id(all_edges);
  // Type-driven grouping includes RECURSIVE edges when the recursion
  // is STRUCTURAL DESCENT: resolving recursion to monomorphic
  // contours is core IFA design, and the machinery is already in
  // place -- when a recursive edge splits away, record_backedges
  // plants the recursion's pnode in the product's
  // pending_es_backedge_map, and check_split binds it next pass to
  // the same ES as its (split-off) caller contour; polymorphic
  // recursion then re-splits level by level until each contour is
  // monomorphic (leaf contours converge when per-contour condition
  // folding kills the recursive branch). The old blanket exclusion
  // made a self-recursive function with one caller permanently
  // unsplittable (the non_rec==1 short-circuit below): its formal
  // stayed a union of ALL recursion depths' types -- pyc issues/025
  // R1 item 5, deepcopy's `obj` boxed to void*.
  //
  // The separability gate: a recursive edge only joins the grouping
  // when the recursion is LEVEL-DESCENDING at the confluence
  // position -- its type there must be IDENTICAL TO or DISJOINT FROM
  // every other edge's (deepcopy's {outer-list} -> {inner-lists} ->
  // {int64}: each level's actuals partition cleanly, every call site
  // stays monomorphic after the split, no runtime dispatch is ever
  // needed between the same-class level contours). A PARTIAL overlap
  // (same-shape recursion over one union, e.g. a kind-discriminated
  // Expr tree whose lhs/rhs actuals are {Expr#1, Expr#2, None}
  // against a caller's {Expr#2}) means the recursion must stay fused
  // with its caller contour: splitting it both re-derives forever
  // (each product recreates the same confluence; the union's
  // runtime-dead members, e.g. None, strand in contours where
  // nothing resolves) and fans single call sites out across
  // same-class contours that runtime dispatch cannot discriminate
  // (tests/expr_evaluator.py regressed BOTH ways -- compile
  // diagnostics under an ungated version of this change, a
  // "polymorphic dispatch: no branch matched" abort under a
  // rec-vs-nonrec-only disjointness gate).
  auto ety_at = [&](AEdge *ee) -> AType * {
    AVar *a = avpos ? ee->args.get(avpos) : nullptr;
    return a ? type_intersection(a->out->type, ee->match->formal_filters.get(avpos))
             : fa->type_world.bottom_type;
  };
  // ifa/issues/124 probe: for a named function, dump each edge's actual
  // type at the confluence position against the ES's, and the verdict.
  if (const char *dn = getenv("IFA_DBG_DECIDE")) {
    if (es->fun && es->fun->sym && es->fun->sym->name && !strcmp(es->fun->sym->name, dn)) {
      AVar *es_arg = avpos ? es->args.get(avpos) : nullptr;
      fprintf(stderr, "DECIDE p=%d es=%d av=%d nedges=%d es_type:", analysis_pass, es->id, av->id, all_edges.n);
      if (es_arg) for (CreationSet *c : es_arg->out->type->sorted) fprintf(stderr, " %s#%d", c->sym->name?c->sym->name:"?", c->id);
      fprintf(stderr, "\n");
      for (AEdge *ee : all_edges) if (ee && ee->from) {
        AType *t = ety_at(ee);
        AVar *a = avpos ? ee->args.get(avpos) : nullptr;
        fprintf(stderr, "   edge from_es=%d ety(n=%d):", ee->from->id, t->n);
        for (CreationSet *c : t->sorted) fprintf(stderr, " %s#%d", c->sym->name?c->sym->name:"?", c->id);
        fprintf(stderr, " RAW:");
        if (a) for (CreationSet *c : a->out->sorted) fprintf(stderr, " %s#%d", c->sym->name?c->sym->name:"?", c->id);
        fprintf(stderr, " compat=%d\n", edge_type_compatible_with_entry_set(ee, es, fmark));
      }
    }
  }
  bool have_nonrec = false;
  if (!fsetters)
    for (AEdge *ee : all_edges) if (ee && is_split_caller(ee) && !is_es_recursive(ee)) { have_nonrec = true; break; }
  // ifa/168: a partial overlap is a consequence of not splitting, not
  // evidence against it, when this contour owns the single creation point of
  // a CreationSet whose element is irrepresentable (list.__deepcopy__'s
  // `r = []` holding both the outer and inner copies). The demand -- the
  // irrepresentable element -- decides WHETHER; the edge types decide WHICH.
  bool owns_demanded_cs = false;
  if (!fsetters && recgate_enabled())
    for (CreationSet *c : es->creates)
      if (c && cs_live_defs(c) == 1 && cs_elem_irrepresentable(c)) {
        for (AVar *d : c->defs)
          if (d && d->cs_map && d->cs_map->get(c->sym) == c && d->contour == es) { owns_demanded_cs = true; break; }
        if (owns_demanded_cs) break;
      }
  int nedges = 0, non_rec_edges = 0;
  for (AEdge *ee : all_edges) if (ee) {
    if (!is_split_caller(ee)) continue;
    nedges++;
    bool rec = !fsetters ? is_es_recursive(ee) : is_es_cs_recursive(ee);
    if (rec) {
      // The setter path keeps the blanket exclusion: setter
      // equivalence over recursive DATA (es_cs backedges) isn't
      // level-separable the way argument types are.
      if (fsetters) continue;
      AType *ety = ety_at(ee);
      // No live non-recursive caller: a dead cycle; leave it fused.
      bool separable = have_nonrec && ety->n;
      if (separable) for (AEdge *oe : all_edges) if (oe && oe != ee && is_split_caller(oe)) {
        AType *oty = ety_at(oe);
        if (!oty->n || oty == ety) continue;
        if (type_intersection(ety, oty) != fa->type_world.bottom_type && !owns_demanded_cs) {
          separable = false;
          break;
        }
      }
      if (!separable) continue;
    } else
      non_rec_edges++;
    if (!fsetters) {
      if (!edge_type_compatible_with_entry_set(ee, es, fmark))
        do_edges.add(ee);
      else
        stay_edges.add(ee);
    }
  }
  Vec<AEdge *> tedges;
  tedges.move(do_edges);
  for (AEdge *e : tedges) {
    int compat = 1;
    for (AEdge *ee : stay_edges) {
      compat = edge_type_compatible_with_edge(e, ee, es, fmark) && compat;
    }
    if (compat)
      stay_edges.add(e);
    else
      do_edges.add(e);
  }
  log(LOG_SPLITTING, "[ses] av %d es %d %s%s nedges=%d non_rec=%d do=%d stay=%d\n",
      av->id, es->id, fsetters ? "setters " : "", fmark ? "marks " : "",
      nedges, non_rec_edges, do_edges.n, stay_edges.n);
  ESSplitDecision *dec = new ESSplitDecision;
  dec->av = av;
  dec->es = es;
  dec->avpos = avpos;
  dec->fsetters = fsetters;
  dec->fmark = fmark;
  dec->all_edges.copy(all_edges);
  dec->stay_edges.copy(stay_edges);  // issue 074: for self-product complement eviction
  while (do_edges.n) {
    Vec<AEdge *> these_edges, next_edges;
    AEdge *e = do_edges[0];
    these_edges.add(e);
    for (int i = 1; i < do_edges.n; i++) {
      AEdge *ee = do_edges[i];
      int compat = edge_type_compatible_with_edge(e, ee, es, fmark);
      if (compat)
        these_edges.add(ee);
      else
        next_edges.add(ee);
    }
    if (!next_edges.n && !stay_edges.n) {
      // Remainder stays: this (last) group keeps the original ES.
      log(LOG_SPLITTING, "[ses] av %d es %d short-circuit: single group exhausted (groups=%d)\n", av->id, es->id,
          dec->groups.n);
      break;
    }
    Vec<AEdge *> *g = new Vec<AEdge *>;
    g->copy(these_edges);
    dec->groups.add(g);
    do_edges.move(next_edges);
  }
  if (const char *dn = getenv("IFA_DBG_DECIDE"))
    if (es->fun && es->fun->sym && es->fun->sym->name && !strcmp(es->fun->sym->name, dn))
      fprintf(stderr, "DECIDE-OUT p=%d es=%d av=%d do=%d stay=%d groups=%d\n", analysis_pass, es->id, av->id,
              do_edges.n, stay_edges.n, dec->groups.n);
  if (!dec->groups.n) {
    dec_why = "no_groups";
    return nullptr;
  }
  dec_why = "decided";
  return dec;
}

// ifa/148: applies that report a split while creating no EntrySet. They
// are NOT no-ops: every one re-points edges onto existing contours
// (measured on sudoku5, 501 of 501, 1512 edges). Counted here because the
// opposite was assumed once, and acting on that assumption truncated the
// analysis.



[[nodiscard]] static int apply_entry_set_split(ESSplitDecision *dec) {
  const int aes_before = fa->all_entry_sets.n;
  EntrySet *es = dec->es;
  // ifa/148: does a "no-op" apply actually MOVE any edge? Snapshot each
  // in-edge's target before, compare after. This is the test that decides
  // whether a re-derived split is a state change or genuinely nothing.
  Vec<AEdge *> snap_e;
  Vec<EntrySet *> snap_to;
  if (getenv("IFA_DBG_REPARK") || html_telemetry_on())
    for (AEdge *ee : es->edges) if (ee) { snap_e.add(ee); snap_to.add(ee->to); }
  AVar *av = dec->av;
  MPosition *avpos = dec->avpos;
  int fsetters = dec->fsetters, fmark = dec->fmark;
  if (es->split) {
    log(LOG_SPLITTING, "[ses] av %d es %d apply short-circuit: es->split set\n", av->id, es->id);
    return 0;
  }
  PendingAEdgeEntrySetsMap pending_es_backedge_map;
  for (AEdge *ee : dec->all_edges) if (ee) {
    if (!ee->from) continue;
    // Issue 035: was map_union, which routed through the BASE
    // Map::put (pointer-equality keys) on this content-keyed
    // HashMap AND replaced the value vec on hit; merge each entry
    // through the content-correct map_set_add instead.
    form_Map(MapElemAEdgeEntrySets, x, ee->from->pending_es_backedge_map) if (x->key)
        map_set_add(pending_es_backedge_map, x->key, x->value);
  }
  int split = 0;
  SplitDecision *route_d = nullptr;  // ifa/issues/055: the ledger decision that routed, if any
  bool stay_evicted = false;  // issue 074: self-product complement eviction, once per apply
  // Issue 074: the self-product eviction is only sound when types have
  // CONVERGED (0 violations): then the self-product is a spurious precision
  // flip-flop (pygmy) and resolving it cannot change correctness. With
  // residual violations the union is still widening, so the recorded
  // "home == es" decision is stale and eviction mis-homes real content
  // (amaze/linalg regressed 884->915 / 170->187 without this gate).
  int nviol_this_pass = fa->type_violations.set_count();
  for (Vec<AEdge *> *gp : dec->groups) {
    Vec<AEdge *> &these_edges = *gp;
    AEdge *e = these_edges[0];
    // The group's type partition at the confluence position, on the
    // constant-stripped ->type view (raw ->out re-derives constants
    // differently under the constant cap — issue 033 D4 note). ->type
    // keeps nil (ifa/178), so a group formed BY the nil distinction gets a
    // filter that admits nil (ifa/124: a bottom partition starved the
    // product's formal -- minmax_3arg).
    AType *part = fa->type_world.bottom_type;
    if (avpos)
      for (AEdge *x : these_edges) {
        AVar *a = x->args.get(avpos);
        if (a) part = type_union(part, a->out->type);
      }
    // ifa/issues/101: what KIND of CreationSet is the splitter actually
    // partitioning on? `closure` CSs are minted unique per site x contour
    // (creation_point's `if (s == sym_closure) goto Lunique` bypasses
    // reuse), so a position receiving closures has a type that grows with
    // the contour count and every partition it yields is necessarily
    // first-time. Probe-only.
    // ifa/issues/104 pricing: for each split partition, report whether it
    // mixes list and tuple, and whether the TUPLE CreationSets in it are
    // HOMOGENEOUS (all fields the same type). Representation unification
    // can only merge a tuple into a list layout when it is homogeneous;
    // a heterogeneous tuple is a record and has no list form. Probe-only.
    // ifa/issues/104 (revised goal): how many split partitions contain
    // TUPLES OF THE SAME ELEMENT TYPE BUT DIFFERENT ARITY? Those are
    // distinct record types in pyc today, so any variable holding both
    // is a union -- yet they are ONE type under a list representation
    // (element type T, runtime length), which is exactly shedskin's
    // variable-length homogeneous `tuple<T>`. This is the population a
    // tuple-to-list representation would collapse.
    if (getenv("IFA_DBG_TUPARITY") && avpos) {
      std::map<void *, std::set<int>> arities_by_elem;  // element AType -> arities
      int nhomo = 0, nhet = 0;
      for (CreationSet *c : part->sorted) {
        if (!c->sym || !is_tuple_instance_cs(c)) continue;
        AType *first = nullptr;
        bool homo = true;
        int n = 0;
        for (AVar *fv : c->vars) if (fv) {
          ++n;
          if (!first) first = fv->out->type;
          else if (fv->out->type != first) { homo = false; break; }
        }
        if (!n) continue;
        if (!homo) { ++nhet; continue; }
        ++nhomo;
        arities_by_elem[(void *)first].insert(n);
      }
      int multi = 0;
      for (auto &kv : arities_by_elem) if (kv.second.size() > 1) ++multi;
      if (multi)
        fprintf(stderr, "TUPARITY fun=%s homo=%d het=%d elemtypes=%d MULTIARITY=%d\n",
                es->fun->sym->name ? es->fun->sym->name : "?", nhomo, nhet, (int)arities_by_elem.size(), multi);
    }
    if (getenv("IFA_DBG_TUPHOMO") && avpos) {
      int nlist = 0, ntuple = 0, nhomo = 0, nhet = 0;
      for (CreationSet *c : part->sorted) {
        if (!c->sym) continue;
        if (is_tuple_instance_cs(c)) {
          ++ntuple;
          AType *first = nullptr;
          bool homo = true;
          for (AVar *fv : c->vars) {
            if (!fv) continue;
            if (!first)
              first = fv->out->type;
            else if (fv->out->type != first) { homo = false; break; }
          }
          if (c->vars.n <= 1) homo = true;
          if (homo) ++nhomo; else ++nhet;
        } else if (c->sym->name && !strcmp(c->sym->name, "list"))
          ++nlist;
      }
      if (nlist && ntuple)
        fprintf(stderr, "TUPHOMO mixed fun=%s list=%d tuple=%d homo=%d het=%d\n",
                es->fun->sym->name ? es->fun->sym->name : "?", nlist, ntuple, nhomo, nhet);
    }
    if (getenv("IFA_DBG_SPLITSYM") && avpos) {
      int nclosure = 0, ntotal = 0;
      for (CreationSet *c : part->sorted) {
        ++ntotal;
        if (c->sym == sym_closure) ++nclosure;
      }
      fprintf(stderr, "SPLITSYM p=%d stage=%d fun=%s n=%d closure=%d |", analysis_pass, cur_split_stage,
              es->fun->sym->name ? es->fun->sym->name : "?", ntotal, nclosure);
      for (CreationSet *c : part->sorted)
        fprintf(stderr, " %s", c->sym && c->sym->name ? c->sym->name : "?");
      fprintf(stderr, "\n");
    }
    // Issue 033 stage C (D4, revised): when a type-value group's
    // (position, partition) key was already split for in an EARLIER
    // pass, route the group to that decision's product contour
    // instead of minting a fresh bare ES — the per-pass contour
    // manufacturing behind issue 033's divergence. The product
    // stays a plain bare ES: an earlier revision parked groups on
    // FILTERED entry sets, but a filter is a snapshot of the
    // group's partition, and when an argument widens in a later
    // pass analyze_edge silently drops the complement (there is no
    // per-CS edge fan-out here, unlike split_edges) — fysphun
    // regressed 0 -> 3 "has no type" violations exactly that way.
    // Same-pass repeats keep the legacy parking (grouping within a
    // pass is already consistent), as do mark- and setter-driven
    // groups: those are grouped along dimensions a type partition
    // doesn't characterize (mark distances, setter classes), so
    // partition-keyed routing could merge groups the splitter
    // meant separated.
    EntrySet *product = nullptr;
    uint gsig = 0;
    // issue 065 / 043 shape B: type-stage groups key on the type
    // partition (group_signature); setter/mark-stage groups key on the
    // cross-pass-STABLE setter SITES (setter_site_signature) so they can
    // route across passes too -- previously they were unroutable (the
    // per-ES setter-AVar identity shifts as splitting proceeds), which
    // left the container-method element-CS splits re-minting every pass.
    if (!fsetters && !fmark) {
      if (part != fa->type_world.bottom_type) gsig = group_signature(these_edges, es->fun);
    }
    // Issue 074 Stage 1 / issue 065 gap 2: self-product complement eviction.
    // When this group's ledger home is es ITSELF, the group is es's recorded
    // canonical content and the current detach-the-group path re-derives it
    // forever (pygmy's period-2 flip-flop). Instead keep the group in es and
    // evict the type-compatible COMPLEMENT (stay_edges) to its OWN fresh
    // product, once, so es re-monomorphises to the recorded group. The other
    // do-groups are routed to their own homes by the loop below, so only
    // stay_edges needs re-homing here -- and it goes to a SEPARATE product
    // (never merged with the other groups), avoiding the amaze/linalg
    // regression of the "evict everything into one contour" first cut.
    //
    // ifa/issues/074 (PYC_SELFPROD): the `v > 0` case, which is the
    // majority of the oscillating set and was left as "needs the genuine
    // stale-vs-valid discrimination". Measured 2026-08-14: on all 11
    // TYPE_CONFLUENCE programs, EVERY cross-pass GROUP re-derivation has
    // `recorded == es` -- i.e. it is this case, disabled by the gate, and
    // the fallthrough mints a fresh contour every pass forever.
    //
    // The discriminator the earlier attempt lacked: with types still
    // widening, a recorded "home == es" may be stale, and evicting a
    // stay_edge that legitimately belongs mis-homes real content
    // (amaze 884->915, linalg 170->187). But an edge whose type at this
    // position is DISJOINT from the group's partition cannot belong to
    // the recorded group under any later widening -- type sets only grow,
    // and a disjoint set stays disjoint from `part` only if it never
    // acquires one of part's CSs. So evict only the disjoint complement
    // and leave every overlapping (hence possibly-valid) stay_edge alone.
    if (avpos && gsig && (nviol_this_pass == 0 || selfprod_enabled())) {
      SplitDecision *dd = fa->ledger_find(es->fun, cur_split_stage, avpos, part, gsig);
      if (dd && dd->pass_made != analysis_pass && dd->product == es) {
        bool conservative = nviol_this_pass != 0;
        int mode = selfprod_enabled();
        // Modes 3/4: the DURABLE TYPE KEY as the stale-vs-valid test.
        // `es->type_key` is captured in complete_pass, after the flow
        // fixpoint, so it is the whole-pass-invariant converged type at
        // this position -- unlike `->out->type`, which is this pass's
        // still-widening value and is what modes 1 and 2 (and the
        // 2026-07-30 attempt) tested against. The recorded decision
        // "partition `part` lives in `es`" is still VALID exactly when
        // `es` converged to `part` and nothing else; if its key has moved
        // off `part`, the contour is no longer the recorded partition's
        // home and the decision is stale, so fall through to a normal
        // split. Mode 3 then keeps the group and evicts nothing; mode 4
        // also evicts the complement, which is 1b's full action.
        if (conservative && mode >= 3) {
          bool ok;
          if (mode <= 4) {
            // 3/4: is `es` still exactly the recorded partition's home?
            AType *k = es->type_key_pass >= 0 ? es->type_key.get(avpos) : nullptr;
            ok = k == part;
          } else {
            // 5: has `es` LOCALLY converged? 1b's `nviol_this_pass == 0`
            // is a whole-program convergence proxy for "the recorded
            // home == es decision is settled"; the property it actually
            // needs is per-CONTOUR. A contour whose durable type key is
            // identical on two consecutive passes has stopped moving
            // even though the program has not, so its self-product is a
            // stable flip-flop (pygmy's case) rather than a union still
            // widening -- which is exactly the discrimination the
            // 2026-07-30 attempt lacked.
            // 5: stability only. 6: stability OR a period-2 flip-flop.
            //
            // ifa/issues/074: mode 5 cannot fire inside the very disease
            // it names. Measured on
            // tests/deepcopy_recursive_nested_growth.py: es 119 of `total`
            // is evaluated 40 times and returns "stale" on every one,
            // because the group this test would pin keeps being ejected
            // to es 138 and dragged back by the ledger route -- and that
            // motion is what changes 119's key each pass. A test that
            // demands "has stopped moving" can never hold while its own
            // remedy is what keeps the contour moving.
            //
            // A period-2 flip-flop IS settled, just not constant: the
            // contour has two states and alternates. That is exactly the
            // "stable flip-flop rather than a union still widening"
            // the mode-5 comment above describes, and capture_type_keys
            // already computes the predicate for its own `census.kd_flip`
            // counter.
            ok = es->type_key_pass == analysis_pass && es->key_hash[0] &&
                 (es->key_hash[0] == es->key_hash[1] ||
                  (mode >= 6 && es->key_hash[0] == es->key_hash[2] && es->key_hash[0] != es->key_hash[1]));
          }
          if (getenv("IFA_DBG_INCOMPAT"))
            fprintf(stderr, "SELFPROD p=%d fun=%s#%d es=%d %s\n", analysis_pass,
                    es->fun->sym->name ? es->fun->sym->name : "?", es->fun->sym->id, es->id,
                    ok ? "VALID" : "stale");
          if (!ok) goto Lnormal_split;  // stale: today's behaviour
          if (mode == 3) continue;      // valid: keep the group, evict nothing
        } else if (conservative && mode == 2) {
          // Mode 2: keep the group in `es` but evict NOTHING. Drops the
          // fresh-contour mint without re-homing any edge.
          continue;
        }
        if (!stay_evicted) {
          stay_evicted = true;
          EntrySet *scomp = nullptr;
          for (AEdge *x : dec->stay_edges) if (x && x->from && x->to == es) {
            if (conservative && mode == 1) {
              AVar *xa = x->args.get(avpos);
              if (!xa) continue;
              AType *xt = type_intersection(xa->out->type, x->match->formal_filters.get(avpos));
              if (!xt->n || type_intersection(xt, part) != fa->type_world.bottom_type) continue;
            }
            if (getenv("IFA_DBG_CHURN"))
              fprintf(stderr, "[churn-evict] p=%d stage=%d fun=%s es=%d edge_to=%d scomp=%d\n", analysis_pass,
                      cur_split_stage, es->fun->sym->name ? es->fun->sym->name : "?", es->id, x->to ? x->to->id : -1,
                      scomp ? scomp->id : -1);
            x->to = 0;
            if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_detach[cur_split_stage];
            x->filtered_args.clear();
            es->edges.del(x);
            if (!scomp) {
              set_entry_set(x);
              scomp = x->to;
              if (!scomp->split) scomp->split = es;
            } else
              set_entry_set(x, scomp);
            record_backedges(x, es, pending_es_backedge_map);
            if (getenv("IFA_DBG_CHURN"))
              fprintf(stderr, "[churn-scomp] p=%d e=%d es=%d -> %d\n", analysis_pass, x->id, es->id,
                      x->to ? x->to->id : -1);
            split = 1;
          }
        }
        continue;  // keep this (self-product) group in es
      }
    }
  Lnormal_split:;
    if (avpos && gsig) {
      SplitDecision *d = fa->ledger_find(es->fun, cur_split_stage, avpos, part, gsig);
      route_d = d;  // ifa/issues/055: visible at the routing block below
      if (getenv("IFA_DBG_CHURN")) {
        fprintf(stderr, "[churn-look] p=%d fun=%s es=%d gsig=%u found=%d pass_made=%d product=%d self=%d",
                analysis_pass, es->fun->sym->name ? es->fun->sym->name : "?", es->id, gsig, d ? 1 : 0,
                d ? d->pass_made : -1, (d && d->product) ? d->product->id : -1,
                (d && d->product == es) ? 1 : 0);
        // ifa/issues/101: the EDGE SET behind the signature. Two ledger
        // records naming each other's contour are either one group
        // cycling (same edges) or two groups swapping (disjoint edges);
        // only the edge identities tell them apart.
        fprintf(stderr, " edges=%d [", these_edges.n);
        for (AEdge *x : these_edges) fprintf(stderr, " %d", x->id);
        fprintf(stderr, " ] from=[");
        for (AEdge *x : these_edges) fprintf(stderr, " %d", x->from ? x->from->id : -1);
        fprintf(stderr, " ]\n");
      }
      // The display no longer gates this ROUTE either (see update_display):
      // it was the dominant reason a group with a recorded product
      // re-minted instead of routing (074's `es_othermint`, 064's
      // phantom method display).
      // A route is not re-checked against what now lives in the product.
      // Gating it (PYC_ROUTEGATE) stopped deepcopy_recursive_nested_growth's
      // period-2 churn only by minting instead (ess 144 -> 279); deleted
      // (ifa/074, ifa/146). PYC_SELFPROD=6 fixes the oscillation instead.
      if (d && d->pass_made != analysis_pass && d->product && d->product != es &&
          es_preserves_filters(es, d->product)) {
        product = d->product;
        // ifa/issues/101: break a ledger cycle. If `product` was itself
        // routed to `es` earlier, the two contours are, by the ledger's
        // own testimony, homes for the same group; following both
        // records alternates for ever. Pin deterministically to the
        // lower id -- and when that is `es`, decline the route entirely
        // so the group simply stays put.
        // Mode 3: keep the ROUTE RELATION ACYCLIC. Refuse (by pinning to
        // the cycle's lowest-id member) any route that would close a
        // cycle of any length, instead of pattern-matching the 2-cycle.
        if (routecycle_enabled() >= 3) {
          Vec<EntrySet *> path, seen;
          if (route_reaches(product, es, path, seen)) {
            EntrySet *canon = es;
            for (EntrySet *x : path) if (x && x->id < canon->id) canon = x;
            if (getenv("IFA_DBG_CHURN"))
              fprintf(stderr, "[churn-cycleN] p=%d fun=%s es=%d -> %d closes a %d-cycle, pinning to %d\n",
                      analysis_pass, es->fun->sym->name ? es->fun->sym->name : "?", es->id, product->id, path.n,
                      canon->id);
            d->product = canon;
            if (canon == es) continue;  // already home: no route, no split
            product = canon;
          }
          if (product) {
            Vec<EntrySet *> *adj = fa->route_adj.get(es);
            if (!adj) { adj = new Vec<EntrySet *>; fa->route_adj.put(es, adj); }
            // Mode 4 is the literal "never re-assign to an EntrySet this
            // source has been routed to before". It is STRICTLY stronger
            // than mode 3 and, unlike it, refuses the STABLE case too:
            // in the steady state a re-derived group is routed to the
            // same home every pass, which is the ledger working, not
            // churning. Kept as a knob to make that difference
            // measurable rather than argued.
            if (routecycle_enabled() >= 4 && adj->in(product)) continue;
            adj->set_add(product);
          }
        } else if (routecycle_enabled()) {
          EntrySet *back = fa->route_last.get(product);
          if (back == es) {
            // A <-> B. Measured on linalg's __deepcopy__: ONE edge (2633,
            // from contour 797), one group, two signatures -- the callee
            // is recursive, so its result flows back into the caller's
            // variable and feeds the next call's argument, giving the
            // group two argument-type states that each name the other's
            // contour. No signature computed from current types can be
            // stable through that; the period-2 cycle IS the settled
            // state, exactly as for PYC_SELFPROD=6.
            EntrySet *canon = (es->id < product->id) ? es : product;
            if (getenv("IFA_DBG_CHURN"))
              fprintf(stderr, "[churn-cycle] p=%d fun=%s es=%d <-> product=%d, pinning to %d\n", analysis_pass,
                      es->fun->sym->name ? es->fun->sym->name : "?", es->id, product->id, canon->id);
            if (routecycle_enabled() >= 2) {
              // Pin the ledger to the canonical contour so BOTH
              // signatures agree from here on, then leave the group
              // alone when it is already there. Mode 1 instead declined
              // the route, which only sent the group down the mint path
              // and regrew contours (linalg ess 722 -> 901).
              d->product = canon;
              if (canon == es) {
                fa->route_last.put(es, es);
                continue;  // already home: no route, no split
              }
              product = canon;
            } else if (es->id < product->id)
              product = nullptr;  // mode 1: keep the group here (measured: worse)
          }
          if (product) fa->route_last.put(es, product);
        }
        ++fa->dup_split_attempts;
        if (getenv("IFA_DBG_INCOMPAT"))
          fprintf(stderr, "REDERIVE p=%d ROUTE fun=%s#%d es=%d -> product=%d first_pass=%d\n", analysis_pass,
                  es->fun->sym->name ? es->fun->sym->name : "?", es->fun->sym->id, es->id, d->product->id,
                  d->pass_made);
        log(LOG_SPLITTING, "[ledger] ROUTE group es %d fun %s %d pos %p part %p/%d sig %u -> product %d (first pass %d)\n",
            es->id, es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id, (void *)avpos, (void *)part,
            part->sorted.n, gsig, d->product->id, d->pass_made);
      }
    }
    if (product) {
      if (!product->split) product->split = es;
      if (!product->split_origin) product->split_origin = es;
      // ifa/issues/055: is this the same route as last pass?
      bool stable_route = route_d && (route_d->last_route_pass == analysis_pass - 1) &&
                          (route_d->last_route_product == product);
      if (route_d) { route_d->last_route_pass = analysis_pass; route_d->last_route_product = product; }
      for (AEdge *x : these_edges) {
        if (getenv("IFA_DBG_CHURN"))
          fprintf(stderr, "[churn] p=%d stage=%d fun=%s es=%d edge_to=%d product=%d noop=%d\n", analysis_pass,
                  cur_split_stage, es->fun->sym->name ? es->fun->sym->name : "?", es->id, x->to ? x->to->id : -1,
                  product->id, x->to == product ? 1 : 0);
        x->to = 0;
        if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_detach[cur_split_stage];
        x->filtered_args.clear();
        es->edges.del(x);
        set_entry_set(x, product);
        // ifa/133: the table learns from this route too, so the next pass
        // does not have to re-derive the type partition to reproduce it.
        record_backedges(x, es, pending_es_backedge_map);
        if (getenv("IFA_DBG_CHURN"))
          fprintf(stderr, "[churn-ledger] p=%d e=%d es=%d -> %d%s\n", analysis_pass, x->id, es->id,
                  product ? product->id : -1, stable_route ? " (stable, no progress)" : "");
        // ifa/issues/055: routing a re-derived group to the SAME home it
        // went to on the previous pass is the ledger working, not new
        // information. Claiming progress for it keeps analyze_again true
        // for ever: measured on plcfrs and its 36-line repro as
        // `TYPE_CONFL returned=1 d_ess=0 d_css=0` on every pass to the
        // cap, which starves SETTER and everything after it. Do the
        // routing, but do not call it progress.
        if (!stable_route || routestable_enabled() == 0) split = 1;
        else stable_route_moved = true;
        log(LOG_SPLITTING, "SPLIT ES %d (ledger) %s %d from %d -> %d\n", es->id,
            es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id, x->pnode->lvals[0]->sym->id,
            x->to->id);
      }
    } else {
      for (AEdge *x : these_edges) {
        if (getenv("IFA_DBG_CHURN"))
          fprintf(stderr, "[churn-mint] p=%d stage=%d fun=%s es=%d edge=%d edge_to=%d gsig=%u\n", analysis_pass,
                  cur_split_stage, es->fun->sym->name ? es->fun->sym->name : "?", es->id, x->id,
                  x->to ? x->to->id : -1, gsig);
        x->to = 0;
        if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_detach[cur_split_stage];
        x->filtered_args.clear();
        es->edges.del(x);
      }
      for (AEdge *x : these_edges) {
        Vec<AEdge *> new_edges;
        // ifa/146 F: `&& !fmark` dropped -- with the mark stages gone (D)
        // no caller passes SPLIT_MARK, so fmark is always 0. What remains
        // is "this split's discriminator was argument TYPES, not setters",
        // which is the half of HARDREUSE mode 5's rationale still live.
        //
        // `dec->type_only`: ESBLOCK's groups are type-IDENTICAL (it splits
        // by creation point), so a type-keyed reuse finds the sibling that
        // holds last pass's complement and re-mixes the two. Measured on
        // `softrender`: `__init__` es=909 -> es=71 -> es=909 ... with all 8
        // edges back in one contour every pass, 101 passes to the cap. At
        // HEAD the edges also differed in literals (ifa/169), which kept
        // the type keys apart by accident.
        cur_split_type_only = (!fsetters && dec->type_only) ? 1 : 0;
        make_entry_set(x, new_edges, es, e->to);
        cur_split_type_only = 0;
        if (getenv("IFA_DBG_CHURN"))
          fprintf(stderr, "[churn-mint-to] p=%d es=%d edge=%d -> %d\n", analysis_pass, es->id, x->id,
                  x->to ? x->to->id : -1);
        if (x->to != es) {
          record_backedges(x, es, pending_es_backedge_map);
          split = 1;
          log(LOG_SPLITTING, "SPLIT ES %d %s%s%s %d from %d -> %d\n", es->id, fsetters ? "setters " : "",
              fmark ? "marks " : "", es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id,
              x->pnode->lvals[0]->sym->id, x->to->id);
        }
      }
      // ifa/133 probe: did the demanded GROUP stay together? `these_edges`
      // is one partition of the demand; if its members end up in different
      // contours, the split did not apply the partition it computed.
      if (getenv("IFA_DBG_GROUPSPLIT")) {
        Vec<EntrySet *> homes;
        for (AEdge *x : these_edges) if (x->to) homes.set_add(x->to);
        ++census.grp_total;
        if (homes.set_count() > 1) {
          ++census.grp_scattered;
          fprintf(stderr, "[groupsplit] p=%d fun=%s es=%d group_of=%d -> %d distinct contours\n", analysis_pass,
                  es->fun->sym->name ? es->fun->sym->name : "?", es->id, these_edges.n, homes.set_count());
        }
      }
      // Issue 033 stage A: record the group's product for cross-pass
      // routing. `gsig` was computed above for the right stage (type ->
      // group_signature, setter/mark -> setter_site_signature); a
      // setter/mark group records regardless of the (often bottom) type
      // partition. gsig == 0 means no stable identity this pass -- neither
      // route nor record.
      if (avpos && gsig) {
        EntrySet *gproduct = nullptr;
        for (AEdge *x : these_edges) if (x->to && x->to != es) {
          gproduct = x->to;
          break;
        }
        if (gproduct) {
          SplitDecision *d = fa->ledger_find(es->fun, cur_split_stage, avpos, part, gsig);
          if (!d)
            fa->ledger_add(es->fun, cur_split_stage, avpos, part, gproduct, gsig);
          else if (d->pass_made != analysis_pass) {  // intra-pass repeats aren't re-derivation
            ++fa->dup_split_attempts;
            ++fa->rederive_churn;  // minted a product the ledger already named
            if (getenv("IFA_DBG_INCOMPAT"))
              fprintf(stderr, "REDERIVE p=%d GROUP fun=%s#%d es=%d recorded=%d now=%d first_pass=%d\n",
                      analysis_pass, es->fun->sym->name ? es->fun->sym->name : "?", es->fun->sym->id, es->id,
                      d->product ? d->product->id : -1, gproduct->id, d->pass_made);
            log(LOG_SPLITTING,
                "[ledger] DUP group es %d fun %s %d stage %d pos %p part %p/%d (first pass %d, product %d)\n",
                es->id, es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id, cur_split_stage,
                (void *)avpos, (void *)part, part->sorted.n, d->pass_made, d->product ? d->product->id : -1);
          }
        }
      }
    }
  }
  if (split && getenv("IFA_DBG_REPARK")) {
    int moved = 0;
    for (int i = 0; i < snap_e.n; i++)
      if (snap_e.v[i]->to != snap_to.v[i]) ++moved;
    fprintf(stderr, "[repark] p=%d es=%d new_ess=%d edges=%d moved=%d\n", analysis_pass, es->id,
            fa->all_entry_sets.n - aes_before, snap_e.n, moved);
  }
  if (split) {
    if (html_telemetry_on()) {
      cchar *sk = cur_split_subkind
                      ? cur_split_subkind
                      : (fsetters ? (fmark ? "MARK_SETTER_COMPAT" : "SETTER_COMPAT")
                                  : (fmark ? "MARK_TYPE_COMPAT" : "TYPE_COMPAT"));
      html_record_es_split(fa, cur_split_stage, sk, es, av, avpos, fsetters, fmark, snap_e, snap_to, aes_before,
                           cur_split_demand_cs, cur_split_viol, cur_split_note);
    }
    ++census.aes_apply_split;
    if (fa->all_entry_sets.n == aes_before) {
      ++census.aes_apply_split_nogrowth;
      if (getenv("IFA_DBG_REDERIVE"))
        fprintf(stderr, "[rederive] p=%d stage=%d es=%d fun=%s split=1 but created NO EntrySet\n", analysis_pass,
                cur_split_stage, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?");
    }
  }
  return split;
}

[[nodiscard]] static int split_entry_set(AVar *av, int fsetters, int fmark, int fdynamic) {
  EntrySet *es = (EntrySet *)av->contour;
  const bool dbg = getenv("IFA_DBG_SESWHY") != nullptr;
  if (es->split) {
    log(LOG_SPLITTING, "[ses] av %d es %d short-circuit: es->split set\n", av->id, es->id);
    if (dbg) fprintf(stderr, "[seswhy] es=%d ALREADY_SPLIT\n", es->id);
    return 0;
  }
  if (fdynamic)
    if (split_edges(av, fsetters, fmark)) {
      if (dbg) fprintf(stderr, "[seswhy] es=%d split_edges\n", es->id);
      return 1;
    }
  ESSplitDecision *dec = decide_entry_set_split(av, fsetters, fmark);
  if (dbg) fprintf(stderr, "[seswhy] es=%d %s %s\n", es->id, dec ? "DECIDED" : "NO_DECISION", dec_why);
  return dec ? apply_entry_set_split(dec) : 0;
}


// Per-pass reset. NOTE what deliberately SURVIVES a pass (survey
// S3) -- the analysis re-derives flow state from scratch each
// pass, but identity-carrying caches persist:
//   - av->cs_map: CreationSet identity across passes. Load-bearing:
//     consumers hold positional slots into these CSs (see the
//     issue-030 fixpoint fix in make_closure_var; the invariant is
//     "a CS's positional vars[i] must be fed by every pass that
//     feeds the CS, regardless of which Var carries the value").
//   - av->container: structural parenthood, stable across passes.
//   - av->type / av->ivar_offset: written post-convergence by clone.
//   - av->match_cache: SURVIVES across passes (issue 033 S4-E,
//     2026-07-14; reverses survey P2's clear-to-bound-growth).
//     Soundness: entries key on exact canonical AType pointers at
//     every position including nested CS vars (canonical ATypes are
//     never cleared), the visibility PNode, and the closure/partial
//     flags; the match result additionally depends only on the
//     pattern tables, which are fixed for the whole convergence
//     (add_patterns has no mid-FA caller). A stale entry therefore
//     misses, never lies. The payoff: flow re-derives the same
//     monotone type-growth sequence every pass (post-035
//     determinism), so pass k's pattern_match calls are pass k-1's
//     -- retention converts nearly all of them to hits (pygasus:
//     ~25% miss rate -> <1%, match 54s -> seconds). Growth is
//     bounded by distinct (send x type-state) over one convergence;
//     if a future frontend runs multiple FA convergences in one
//     process, this needs a generation stamp -- today there is
//     exactly one FA per process.
//   - av->num_coerce: numeric-confluence coercion target (issue
//     025), set between passes by fa_coerce_numeric_confluences.
//     MUST survive: it has to be in force from the first instant
//     of the next pass so type_coerce_numeric_constants is
//     element-wise monotone for the whole pass.
// ifa/issues/111: the four populations AVar state lives in. Named once
// here because every attempt that open-coded them missed one:
//   1. Var::avars, reached via allsyms + pdb->funs (as foreach_var)
//   2. cs->vars
//   3. the CreationSet ELEMENT AVar (get_element_avar)
//   4. e->filtered_args
// clear_results reaches all four through clear_var/clear_cs/clear_edge;
// anything else that needs them should use this rather than a fifth
// hand-rolled walk.

// ifa/issues/111 M3 (third cut): scope the VALUE reset with a predicate
// applied HERE, instead of maintaining a second enumeration.
//
// AVar state lives in four populations -- Var::avars via foreach_var,
// cs->vars, e->filtered_args, and the CreationSet element AVar via
// get_element_avar -- and clear_results' walk is the only code that
// knows all four. Earlier cuts re-implemented that walk and kept
// discovering populations by hitting assertion failures. Every one of
// those funnels through clear_avar, so gating it here is complete by
// construction.
//
// Non-null means selective: clear only AVars in the set.
static Vec<AVar *> *fa_clear_only = nullptr;
// issues/196: PYC_MC_EVICT=K (default 2), see match_cache_evict.
static int mc_evict_k = -1;
static long mc_evicted = 0;

static void clear_avar(AVar *av) {
  if (fa_clear_only && !fa_clear_only->set_in(av)) {
    // Preserved: keep the value AND its setter equivalence class.
    // setter_class is assigned by a SPLITTER STAGE, which only visits
    // what the propagation re-derived -- so a preserved AVar is never
    // re-classed. same_eq_classes asserts every member of a Setters set
    // has a class, so zeroing the pair here (two earlier attempts) left
    // preserved AVars classless inside sets rebuilt this pass. Setter
    // state therefore travels WITH the value state: preserve both, and
    // preserve the interning table (cannonical_setters, clear_results)
    // so the class pointers stay valid.
    if (av->lvalue) clear_avar(av->lvalue);
    return;
  }
  if (av->match_cache && mc_evict_k > 0) mc_evicted += match_cache_evict(av, mc_pass_epoch - mc_evict_k);
  av->gen = 0;
  av->in = fa->type_world.bottom_type;
  av->out = fa->type_world.bottom_type;
  av->restrict = 0;
  av->restrict_pred = RP_None;
  av->restrict_pred_cls = nullptr;
  av->restrict_pred_classes = nullptr;
  av->backward.clear();
  av->forward.clear();
  av->arg_of_send.clear();
  av->live_arg = 0;
  av->gates_flow = 0;
  av->needs_fat = 0;
  av->dirty = 0;  // issue 033 M4 probe
  if (av->lvalue) clear_avar(av->lvalue);
}

static void clear_var(Var *v) {
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) clear_avar(v->avars[i].value);
}

static void clear_edge(AEdge *e) {
  e->es_backedge = 0;
  e->es_cs_backedge = 0;
  e->args.clear();
  e->rets.clear();
  // `match` is null on an edge get_AEdges minted for a (pnode, fun)
  // pair that dispatch has not bound yet -- reachable now that
  // clear_results walks fa->all_aedges rather than only the edges of
  // reached contours (ifa/issues/098). Such an edge has nothing else
  // per-pass on it, but the null check has to be here.
  if (e->match) e->match->formal_filters.clear();
  form_MPositionAVar(x, e->filtered_args) clear_avar(x->value);
}

// ifa/issues/111 M3: EntrySets whose constraints must be rebuilt.
// Non-null means selective.
static Vec<EntrySet *> *fa_rebuild_only = nullptr;

static void clear_es(EntrySet *es) {
  // Structural, rebuilt by the top-edge TRAVERSAL, which still runs in
  // full -- so it is cleared in full. Left alone it does not go stale,
  // it ACCUMULATES, because the traversal appends to it.
  es->out_edges.clear();
  es->walked.clear();
  es->resume.clear();
  es->backedges.clear();
  es->cs_backedges.clear();
  es->creates.clear();
  // live_pnodes is the actual lever: an ES that keeps it skips
  // add_es_constraints entirely, which is the per-pass work being
  // saved. An ES whose AVars were cleared MUST lose it -- clear_avar
  // dropped the flow edges and add_es_constraints is the only thing
  // that rebuilds them.
  if (!fa_rebuild_only || fa_rebuild_only->set_in(es)) {
    es->live_pnodes.clear();
    es->returns = 0;
    es->raises = 0;
  }
}

static void clear_cs(CreationSet *cs) {
  cs->defs.clear();
  cs->ess.clear();
  cs->es_backedges.clear();
  for (AVar *v : cs->vars) clear_avar(v);
  if (cs->added_element_var) clear_avar(get_element_avar(cs));
  cs->closure_used = 0;
  cs->unknown_vars.clear();
}

// ifa/issues/098: `fa->pdb->funs`, not `fa->funs`. The latter is the
// set of functions the last completed pass REACHED, so a function that
// drops out of the call graph for a pass and comes back later kept its
// AVars' values across the gap. pdb->funs is every function FA can
// dispatch to (build_patterns/build_arg_positions are built from it),
// so it is the correct domain for a reset -- and a strict superset, so
// the post-convergence users of foreach_var (set_void_lub_types_to_void,
// remove_unused_closures) just visit some extra bottom-typed AVars,
// which are no-ops for both.
//
// Each Var once. A global is in the Vars of every function that uses it, and
// `pfn` walks all of a Var's AVars: visited per function, a global all of the
// library uses (pyc's exception slot) made this functions x contours.
static void foreach_var(void (*pfn)(Var *)) {
  static int walk = 0;
  ++walk;
  auto once = [&](Var *v) {
    if (v->visit == walk) return;
    v->visit = walk;
    pfn(v);
  };
  for (Sym *s : fa->pdb->if1->allsyms) if (s->var) once(s->var);
  for (Fun *f : fa->pdb->funs) for (Var *v : f->fa_all_Vars) once(v);
  for (Var *v : fa_internal_vars) once(v);
}

struct ClearVarFn {
  static void F(Var *v) { clear_var(v); }
};

// Reset every piece of state a pass derives, so the next pass starts
// from bottom everywhere. See FA::all_aedges (fa.h) for why this walks
// the authoritative registries rather than `fa->ess`/`fa->css` (which
// describe what the last pass reached, not what needs resetting), and
// analyze_to_convergence for why it now runs before EVERY pass rather
// than only after a splitting one. Identity-carrying state that must
// survive a pass is listed in clear_avar's comment.
// ifa/issues/111 M3: the set the NEXT pass must clear. Computed here,
// at end of pass, because clear_avar destroys `forward` -- by the time
// analyze_to_convergence wants it, the graph it is derived from is
// gone. Empty means "clear nothing", which is only correct after a
// pass that changed nothing; analyze_to_convergence checks
// fa_selective_armed rather than emptiness so the very first pass
// (which has no predecessor state to preserve) still clears fully.
static Vec<AVar *> fa_invalidate_avars;
static bool fa_selective_armed = false;

// ifa/issues/111 M3: clear only what the last pass's splitting could
// have invalidated, instead of the whole program.
//
// The set is fa_invalidate_avars, computed by
// probe_invalidation_closure() at END of the previous pass (it must be:
// clear_avar destroys `forward`, the graph the closure is derived
// from). Soundness rests on the invariant in the issue -- within a pass
// the fixed point only GROWS, a split REFINES, so a split contour's
// AVars can end lower and must go to bottom, as must anything
// transitively forward-reachable from them; everything else has
// unchanged inputs and its old value is still its fixed point.
//
// Returns false when it declines, so the caller falls back to the full
// reset rather than silently doing less.
static void clear_results();  // ifa/issues/111 M3: selective path reuses it

static bool clear_results_selective() {
  if (!ifa_selective || !fa_selective_armed) return false;

  // What to reset: the closure the last pass's splitting invalidated,
  // plus every AVar of an EntrySet the last pass did NOT reach. The
  // second set is ifa/issues/098's trap -- such an ES holds values from
  // whenever it was last reached, which no amount of forward-
  // reachability from THIS pass's splits will find. `ess_set` is the
  // reached set; `all_entry_sets` is authoritative.
  static Vec<AVar *> to_clear;
  static Vec<EntrySet *> to_rebuild;
  to_clear.clear();
  to_rebuild.clear();
  for (AVar *av : fa_invalidate_avars) if (av) to_clear.set_add(av);
  for (EntrySet *es : fa->all_entry_sets) {
    if (!es || fa->ess_set.set_in(es)) continue;
    to_rebuild.set_add(es);
    for (Var *v : es->fun->fa_Vars) to_clear.set_add(make_AVar(v, es));
  }

  // An AVar's owning EntrySet needs its constraints rebuilt too:
  // clear_avar drops the flow edges and only add_es_constraints
  // restores them.
  Vec<void *> es_ptrs;
  for (EntrySet *es : fa->all_entry_sets) if (es) es_ptrs.set_add((void *)es);
  for (AVar *av : to_clear)
    if (av && av->contour && es_ptrs.set_in(av->contour))
      to_rebuild.set_add((EntrySet *)av->contour);

  // One walk, the SAME walk the full reset uses -- the predicates are
  // applied inside clear_avar and clear_es. That is the whole point of
  // this cut: a parallel enumeration kept missing AVar populations.
  fa_clear_only = &to_clear;
  fa_rebuild_only = &to_rebuild;
  clear_results();
  fa_clear_only = nullptr;
  fa_rebuild_only = nullptr;

  for (EntrySet *es : to_rebuild) if (es && !es->in_es_worklist) {
    es->in_es_worklist = 1;
    fa->es_worklist.enqueue(es);
  }

  if (getenv("IFA_DBG_CLOSURE"))
    fprintf(stderr, "SELCLEAR pass=%d cleared_avars=%d rebuilt_ess=%d of %d\n",
            analysis_pass, to_clear.count(), to_rebuild.count(), fa->all_entry_sets.n);
  return true;
}

static void clear_results() {
  field_writes_seen.clear();  // issues/128 step 3: this pass's writes only
  field_writes.clear();
  foreach_var(clear_var);
  for (CreationSet *cs : fa->all_creation_sets) clear_cs(cs);
  for (EntrySet *es : fa->all_entry_sets) clear_es(es);
  for (AEdge *e : fa->all_aedges) clear_edge(e);
}

// Issue 025 numeric unification (see fa.h decl and AVar::num_coerce).
// For each BOXING violation whose AVar mixes ONLY numeric basic
// types and where at least one member is a numeric CONSTANT narrower
// than the widest member: annotate the AVar with the widest type.
// The next pass then coerces the constant at exactly this (Var,
// contour) flow point -- flow- and contour-sensitive, unlike any
// source-level rewrite (the same `x = 0` MOVE may feed an int-only
// specialization that must keep int, and the confluence may arise
// hops from any MOVE, e.g. against a restrict-narrowed monomorphic
// numeric). Runtime (non-constant) narrow members are left alone --
// they would need an inserted conversion -- so their violations
// persist and are reported honestly. Terminates: each call either
// annotates a previously-unannotated (or wider-retarget) AVar or
// returns 0; targets only widen (coerce_num).
// Annotate `av` if its converged out is a pure-numeric mix.
// Returns 1 when newly annotated (or retargeted wider).
// The numeric basics each coerced AVar held when coerce_annotate widened
// it, for show_numeric_coercions: by report time the coercion has been
// applied and the AVar holds only the widened type. A side table rather
// than an AVar field, since only the warning reads it.
static Map<AVar *, Vec<Sym *> *> coerce_members;

static int coerce_annotate(AVar *av) {
  // ifa/145, author's directive 2026-09-08: "pyc has a strict and
  // permissive mode, and any automatic coercion should be permissive
  // only", and "strict mode should error on anything which would require
  // boxing."
  //
  // This coercion is automatic and OBSERVABLE -- it widens an int member
  // to float, so the program prints `1.0` where CPython prints `1`. That
  // is a permissive-Python fallback, and `--strict` promises none ("hard
  // compile errors on type violations, no permissive-Python fallbacks",
  // pyc.cc:101). It used to run in strict mode anyway, because it asked
  // no mode question at all.
  //
  // Declining here is what makes strict mode correct rather than merely
  // quieter: a `{int64, float64}` mix left standing is caught by the
  // BOXING violation on `cs->vars` (`mixed_basics`, collect_var_type_
  // violations), and with `fruntime_errors` false a type violation is a
  // hard compile error. So strict now errors on exactly the case that
  // would need boxing, which is the rule.
  if (!fruntime_errors) return 0;
  // Cached: coerce_annotate runs per AVar per pass, so a raw getenv here is
  // on a hot path.
  static int dbgwhy_e = -1;
  if (dbgwhy_e < 0) dbgwhy_e = getenv("PYC_DBG_NUMCWHY") ? 1 : 0;
  const bool dbgwhy = dbgwhy_e != 0;
  Sym *w = nullptr;
  Vec<Sym *> basics;
  for (CreationSet *cs : av->out->sorted) {
    Sym *bt = to_basic_type(cs->sym->type);
    if (!bt) continue;  // non-basics don't block (mirrors mixed_basics)
    if (!bt->num_kind) {
      if (dbgwhy && av->out->sorted.n > 1)
        fprintf(stderr, "[numcwhy] av#%d '%s' DECLINED non-numeric basic %s\n", av->id,
                (av->var && av->var->sym && av->var->sym->name) ? av->var->sym->name : "?",
                bt->name ? bt->name : "?");
      return 0;
    }
    basics.set_add(bt);
    w = w ? coerce_num(w, bt) : bt;
  }
  // Need an actual mix: at least two distinct numeric basics.
  if (!w || basics.set_count() < 2) return 0;
  Vec<Sym *> *seen = coerce_members.get(av);
  if (!seen) coerce_members.put(av, (seen = new Vec<Sym *>));
  for (Sym *b : basics) if (b) seen->set_add(b);
  if (av->num_coerce == w) return 0;
  av->num_coerce = w;
  static int dbgnumc_e = -1;
  if (dbgnumc_e < 0) dbgnumc_e = getenv("PYC_DBG_NUMC") ? 1 : 0;
  if (dbgnumc_e) {
    fprintf(stderr, "[numc] annotate %s av#%d '%s' -> %s members:",
            av->contour_is_entry_set ? "ES" : (av->contour == GLOBAL_CONTOUR ? "GLOBAL" : "CS"), av->id,
            av->var && av->var->sym && av->var->sym->name ? av->var->sym->name : "?", w->name ? w->name : "?");
    for (CreationSet *c : av->out->sorted)
      fprintf(stderr, " %s%s", c->sym->name ? c->sym->name : "?", c->sym->constant ? "[const]" : "[runtime]");
    fprintf(stderr, "\n");
  }
  return 1;
}

// ifa/issues/156: split int from float on demand; coerce only last.
//
// The demand: an EntrySet formal holds a pure numeric mix ({int64,
// float64}) at quiescence, which coercion would otherwise widen -- printing
// `1.0` where CPython prints `1`. The confluence is a contour SHARED by call
// sites that carry different numeric kinds, but once the mix has closed a
// loop through it (`a = 2*a - HALF`, `u = 2*u - HALF` both reaching one
// int.__mul__ contour) every in-edge carries the identical union, so no
// type-keyed split can see the difference (156's "self-blinding").
//
// So backtrack each in-edge's actual to its PURE sources -- the seed kinds
// it would carry if this contour did not feed it back -- and partition the
// edges by that seed set. The demand alone decides WHETHER to split; the
// call edges only name the parts (AGENTS.md: reason vs mechanism). After a
// split every pass re-derives from bottom, so the int-seeded group comes
// out int. A genuinely temporal mix (`u = 0` then a float) keeps its own
// seed set {int, float} and is coerced afterwards, as before.
typedef Vec<Sym *> NumKinds;

static void sort_cstrings(Vec<cchar *> &v) {  // small: insertion sort
  for (int i = 1; i < v.n; i++)
    for (int j = i; j > 0 && strcmp(v[j - 1], v[j]) > 0; j--) {
      cchar *t = v[j - 1];
      v[j - 1] = v[j];
      v[j] = t;
    }
}

static bool numeric_kinds(AType *t, NumKinds &k) {  // false if a non-numeric basic is present
  for (CreationSet *cs : t->sorted) {
    Sym *bt = to_basic_type(cs->sym->type);
    if (!bt) continue;
    if (!bt->num_kind) return false;
    k.set_add(bt);
  }
  return true;
}

static void numeric_seeds(AVar *av, EntrySet *splitting, NumKinds &seeds, Vec<AVar *> &visited, int depth) {
  if (!av || depth > 64 || !visited.set_add(av)) return;
  if (av->contour == (void *)splitting) return;  // the loop being broken: neutral
  NumKinds k;
  if (!numeric_kinds(av->out, k) || !k.set_count()) return;
  static int dbgw = -1;
  if (dbgw < 0) dbgw = getenv("IFA_DBG_NUMSPLIT") && atoi(getenv("IFA_DBG_NUMSPLIT")) > 2 ? 1 : 0;
  if (dbgw)
    fprintf(stderr, "%*swalk av#%d '%s' kinds=%d def=%d prim=%s es=%d nback=%d\n", depth * 2, "", av->id,
            av->var && av->var->sym && av->var->sym->name ? av->var->sym->name : "?", k.set_count(),
            av->var && av->var->def && av->var->def->code ? (int)av->var->def->code->kind : -1,
            av->var && av->var->def && av->var->def->prim ? av->var->def->prim->name : "-",
            av->contour_is_entry_set ? ((EntrySet *)av->contour)->id : -1, av->backward.n);
  if (k.set_count() == 1) {  // pure: a seed
    for (Sym *x : k) if (x) seeds.set_add(x);
    static int dbgp = -1;
    if (dbgp < 0) dbgp = getenv("IFA_DBG_NUMSPLIT") && atoi(getenv("IFA_DBG_NUMSPLIT")) > 1 ? 1 : 0;
    if (dbgp)
      fprintf(stderr, "    seed %s from av#%d '%s' depth=%d def=%d\n", k[0] ? k[0]->name : "?", av->id,
              av->var && av->var->sym && av->var->sym->name ? av->var->sym->name : "?", depth,
              av->var && av->var->def && av->var->def->code ? (int)av->var->def->code->kind : -1);
    return;
  }
  PNode *def = av->var ? av->var->def : nullptr;
  if (def && def->code && def->code->kind == Code_SEND && av->contour_is_entry_set) {
    if (def->prim) {
      // a primitive computes from its operands in this same contour
      for (Var *r : def->rvals) if (r && r->sym && !r->sym->is_symbol)
        numeric_seeds(make_AVar(r, (EntrySet *)av->contour), splitting, seeds, visited, depth + 1);
      return;
    }
    // A call: follow THIS call's actuals, not the shared callee. Shortcut:
    // if every callee this call dispatches to returns the SAME pure kind
    // (`(v - u) / 2` is float whichever __truediv__ runs), that kind is the
    // seed. Otherwise the result kind follows the actuals: a call can fan
    // out to int.__sub__ AND float.__sub__ only because its receiver is the
    // very union being broken (`2*a - HALF`), so crediting each callee's
    // return separately would read the loop's float back in.
    Vec<AEdge *> calls;
    bool any = false;
    for (AEdge *e : ((EntrySet *)av->contour)->out_edges) {
      if (!e || e->pnode != def) continue;
      any = true;
      if (e->to != splitting) calls.add(e);  // a result of the loop being broken is neutral
    }
    if (any) {
      NumKinds rk;
      bool pure = calls.n > 0;
      for (AEdge *e : calls) {
        if (!e->to || !e->to->rets.n) { pure = false; break; }
        for (AVar *r : e->to->rets) if (r && !numeric_kinds(r->out, rk)) pure = false;
      }
      if (pure && rk.set_count() == 1) {
        for (Sym *x : rk) if (x) seeds.set_add(x);
        return;
      }
      for (AEdge *e : calls)
        form_Map(MapMPositionAVarElem, x, e->args) if (x->value)
          numeric_seeds(x->value, splitting, seeds, visited, depth + 1);
      return;
    }
  }
  for (AVar *b : av->backward) numeric_seeds(b, splitting, seeds, visited, depth + 1);
}

static cchar *seed_key(NumKinds &k) {  // order-independent name of a seed set
  Vec<cchar *> names;
  for (Sym *x : k) if (x && x->name) names.add(x->name);
  sort_cstrings(names);
  cchar *r = "";
  for (cchar *n : names) r = dupstrs(r, n, ",");
  return if1_cannonicalize_string(if1, r);
}

int fa_split_numeric_confluences() {
  static int dbg = -1;
  if (dbg < 0) dbg = getenv("IFA_DBG_NUMSPLIT") ? 1 : 0;
  int nsplit = 0;
  Vec<EntrySet *> ess;
  ess.copy(fa->ess);
  for (EntrySet *es : ess) {
    if (!es || !es->fun) continue;
    Vec<AEdge *> in;
    for (AEdge *e : es->edges) if (e && e->to == es) in.add(e);
    if (in.n < 2) continue;
    // the demand: some formal of this contour is a pure numeric mix
    MPosition *demand_pos = nullptr;
    form_Map(MapMPositionAVarElem, x, es->args) {
      if (!x->value) continue;
      NumKinds k;
      if (numeric_kinds(x->value->out, k) && k.set_count() > 1) { demand_pos = x->key; break; }
    }
    if (!demand_pos) continue;
    // partition the in-edges by the seed set of their actual at that formal
    Map<cchar *, Vec<AEdge *> *> groups;
    Vec<cchar *> keys;
    bool any_pure = false;
    for (AEdge *e : in) {
      AVar *a = e->args.get(demand_pos);
      NumKinds seeds;
      Vec<AVar *> visited;
      if (a) numeric_seeds(a, es, seeds, visited, 0);
      cchar *key = seed_key(seeds);
      if (seeds.set_count() == 1) any_pure = true;
      Vec<AEdge *> *g = groups.get(key);
      if (!g) { groups.put(key, (g = new Vec<AEdge *>)); keys.add(key); }
      g->add(e);
    }
    if (dbg) {
      fprintf(stderr, "[numsplit?] p=%d fun=%s es=%d in=%d groups:", analysis_pass,
              es->fun->sym->name ? es->fun->sym->name : "?", es->id, in.n);
      for (cchar *k : keys) fprintf(stderr, " {%s}x%d", k, groups.get(k)->n);
      fprintf(stderr, "\n");
    }
    if (keys.n < 2 || !any_pure) continue;
    // the first group keeps `es`; every other group moves to a fresh contour
    sort_cstrings(keys);
    const int aes_before = fa->all_entry_sets.n;
    Vec<AEdge *> snap_e;
    Vec<EntrySet *> snap_to;
    if (html_telemetry_on()) {
      for (AEdge *e : in) if (e) { snap_e.add(e); snap_to.add(e->to); }
    }
    for (int i = 1; i < keys.n; i++) {
      Vec<AEdge *> *g = groups.get(keys[i]);
      EntrySet *tes = nullptr;
      for (AEdge *e : *g) {
        es->edges.del(e);
        e->to = nullptr;
        e->filtered_args.clear();
        set_entry_set(e, tes);
        tes = e->to;
      }
      if (tes && !tes->split) tes->split = es;
      ++nsplit;
      if (dbg)
        fprintf(stderr, "[numsplit] p=%d fun=%s es=%d keeps {%s} x%d; es=%d takes {%s} x%d\n", analysis_pass,
                es->fun->sym->name ? es->fun->sym->name : "?", es->id, keys[0], groups.get(keys[0])->n,
                tes ? tes->id : -1, keys[i], g->n);
    }
    if (html_telemetry_on()) {
      html_record_es_split(fa, cur_split_stage, "NUMERIC_SEED_SPLIT", es, es->args.get(demand_pos), demand_pos, 0, 0,
                           snap_e, snap_to, aes_before, nullptr, nullptr, keys[0]);
    }
  }
  return nsplit;
}

// ifa/156 probe (IFA_DBG_NUMCLASS): where does each remaining int/float mix
// ENTER its contour? Walk back through the same contour's mixed AVars. A
// mix that only ever forms there, from pure-int and pure-float sources, is
// a GENUINE flow merge (one variable holds an int on one path and a float
// on another; no contour split separates that). A mix that arrives already
// mixed through a formal, a call's return, a heap read or a global was
// made somewhere else, and that somewhere is where a split could act.
static void numclass_probe() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_DBG_NUMCLASS") ? 1 : 0;
  if (!e) return;
  std::map<std::string, int> counts;
  for (EntrySet *es : fa->ess) {
    if (!es || !es->fun) continue;
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *av = make_AVar(v, es);
      NumKinds k;
      if (!av || !av->out || !numeric_kinds(av->out, k) || k.set_count() < 2) continue;
      if (av->contour != (void *)es) continue;
      Vec<AVar *> seen, work;
      seen.set_add(av);
      work.add(av);
      bool pure_int = false, pure_float = false;
      std::string entry;
      for (int i = 0; i < work.n && i < 4096; i++) {
        AVar *y = work.v[i];
        for (AVar *x : y->backward) {
          if (!x || !x->out) continue;
          NumKinds xk;
          if (!numeric_kinds(x->out, xk)) continue;
          bool mixed = xk.set_count() >= 2;
          if (x->contour != y->contour) {
            if (!mixed) {
              for (Sym *b : xk) if (b) (b->num_kind == IF1_NUM_KIND_FLOAT ? pure_float : pure_int) = true;
              continue;
            }
            cchar *kind = !x->contour_is_entry_set ? (x->contour == GLOBAL_CONTOUR ? "global" : "heap")
                          : (y->var && y->var->is_filtered) ? "formal" : "call";
            if (entry.empty()) entry = kind;
            continue;
          }
          if (!mixed) {
            for (Sym *b : xk) if (b) (b->num_kind == IF1_NUM_KIND_FLOAT ? pure_float : pure_int) = true;
            continue;
          }
          if (seen.set_add(x)) work.add(x);
        }
      }
      std::string cat = !entry.empty() ? "inherited:" + entry
                        : (pure_int && pure_float) ? "genuine-merge" : "other";
      counts[cat]++;
      if (e && getenv("IFA_DBG_NUMCLASS")[0] == '2')
        fprintf(stderr, "[numclass] %s fun=%s var=%s\n", cat.c_str(),
                es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?",
                v->sym && v->sym->name ? v->sym->name : "-");
    }
  }
  fprintf(stderr, "[numclass] p=%d", analysis_pass);
  for (auto &c : counts) fprintf(stderr, " %s=%d", c.first.c_str(), c.second);
  fprintf(stderr, "\n");
}

// ifa/156 probe (IFA_DBG_NUMORIGIN): follow every int/float mix back ACROSS
// contours to where it first forms -- the AVars whose own direct sources are
// all pure, of both kinds. An origin that is a function-local variable is a
// genuine flow merge (`u = 0` ... `u = halfway`). An origin at a FORMAL is a
// contour whose callers pass different pure kinds: an EntrySet split (the
// 2026-10-03 rung) should have separated it. An origin in a CreationSet's
// content is a field or element written both kinds: a CreationSet split, or
// a genuinely temporal field.
static void numorigin_probe() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_DBG_NUMORIGIN") ? atoi(getenv("IFA_DBG_NUMORIGIN")) : 0;
  if (!e) return;
  auto mixed_kind = [](AVar *a, bool &pi, bool &pf) {
    pi = pf = false;
    NumKinds k;
    if (!a || !a->out || !numeric_kinds(a->out, k)) return -1;
    for (Sym *b : k) if (b) (b->num_kind == IF1_NUM_KIND_FLOAT ? pf : pi) = true;
    return (int)k.set_count();
  };
  Vec<AVar *> seen, work;
  for (EntrySet *es : fa->ess) {
    if (!es || !es->fun) continue;
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *av = make_AVar(v, es);
      bool pi, pf;
      if (av && av->contour == (void *)es && mixed_kind(av, pi, pf) >= 2 && seen.set_add(av)) work.add(av);
    }
  }
  std::map<std::string, int> origins;
  std::set<AVar *> is_origin;
  for (int i = 0; i < work.n && i < 200000; i++) {
    AVar *y = work.v[i];
    bool src_i = false, src_f = false, any_mixed_src = false;
    for (AVar *x : y->backward) {
      bool pi, pf;
      int n = mixed_kind(x, pi, pf);
      if (n < 1) continue;
      if (n >= 2) {
        any_mixed_src = true;
        if (seen.set_add(x)) work.add(x);
      } else {
        src_i |= pi;
        src_f |= pf;
      }
    }
    if (src_i && src_f) {
      is_origin.insert(y);
      std::string cat;
      if (!y->contour_is_entry_set)
        cat = y->contour == GLOBAL_CONTOUR ? "global" : "field";
      else {
        EntrySet *ye = (EntrySet *)y->contour;
        bool formal = y->var && y->var->is_filtered;
        form_Map(MapElemMPositionAVarPair, mp, ye->args) if (mp->value == y) formal = true;
        cat = formal ? "formal" : "local";
      }
      if (any_mixed_src) cat += "+mixed";
      origins[cat]++;
      if (e >= 2) {
        EntrySet *ye = y->contour_is_entry_set ? (EntrySet *)y->contour : nullptr;
        fprintf(stderr, "[numorigin] %s av%d var=%s in=%s%d\n", cat.c_str(), y->id,
                y->var && y->var->sym && y->var->sym->name ? y->var->sym->name : "-",
                ye ? (ye->fun && ye->fun->sym && ye->fun->sym->name ? ye->fun->sym->name : "?") : "cs",
                ye ? ye->id : (y->contour && y->contour != GLOBAL_CONTOUR ? ((CreationSet *)y->contour)->id : -1));
      }
    }
  }
  fprintf(stderr, "[numorigin] p=%d mixed=%d", analysis_pass, work.n);
  for (auto &c : origins) fprintf(stderr, " %s=%d", c.first.c_str(), c.second);
  fprintf(stderr, "\n");
}

int fa_coerce_numeric_confluences(Vec<ATypeViolation *> &violations) {
  (void)violations;  // scan directly: see phi-carrier note below
  numclass_probe();
  numorigin_probe();
  int annotated = 0;
  // Scan every ES-contour variable rather than the BOXING violations:
  // the violation collector deliberately skips Vars
  // only_used_by_phy_or_phi, but the SSU loop-carry temp (the phi
  // carrier) holds the same numeric mix and becomes a C variable at
  // codegen -- leaving it unannotated leaves an _CG_any behind.
  for (EntrySet *es : fa->ess) {
    for (Var *v : es->fun->fa_all_Vars) {
      AVar *av = make_AVar(v, es);
      annotated += coerce_annotate(av);
      if (av->lvalue) annotated += coerce_annotate(av->lvalue);
    }
  }
  // Ivars of compiler-internal `closure` CSs: pyc lowers a
  // function's locals through its closure frame record, so a
  // loop-carried local's storage IS a closure ivar; leaving it
  // unannotated lets the mix cycle back in through the frame.
  //
  // issue 025 (fysphun): user record fields with a PURE numeric mix
  // (`self.x = 0` in __init__, then float values assigned -- a
  // `int64 | float64` field) get the same treatment. Without it the
  // field has no single C type and codegen degrades it to `_CG_void`,
  // breaking arithmetic on it (`(double)(void*)`). coerce_annotate
  // self-gates on a pure-numeric mix -- a field holding class
  // instances, or numeric MIXED with a pointer/class type, has a
  // non-numeric member and is left untouched, so this stays clear of
  // the classtag-dispatch machinery's domain (issues 029/030); only
  // the int-vs-float unboxed-scalar unification pyc already applies to
  // locals is extended to fields.
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->sym) continue;
    bool eligible = cs->sym == sym_closure || (cs->sym->type && cs->sym->type->type_kind == Type_RECORD);
    if (getenv("PYC_DBG_NUMCWHY") && !eligible)
      for (AVar *av : cs->vars)
        if (av && av->out && av->out->sorted.n > 1) {
          int nnum = 0, nbasic = 0;
          for (CreationSet *c : av->out->sorted)
            if (Sym *bt = to_basic_type(c->sym->type)) { ++nbasic; if (bt->num_kind) ++nnum; }
          if (nbasic > 1 && nbasic == nnum)
            fprintf(stderr, "[numcwhy] cs=%d sym=%s var='%s' INELIGIBLE (kind=%d) but holds %d numeric basics\n",
                    cs->id, cs->sym->name ? cs->sym->name : "?",
                    (av->var && av->var->sym && av->var->sym->name) ? av->var->sym->name : "?",
                    cs->sym->type ? (int)cs->sym->type->type_kind : -1, nbasic);
        }
    if (eligible)
      for (AVar *av : cs->vars) annotated += coerce_annotate(av);
    // issues/035: a container's ELEMENT gets the same treatment --
    // deliberately OUTSIDE the `eligible` test above, since a list's
    // CreationSet is neither a closure frame nor a Type_RECORD. `x = n
    // * [0]` then `x[i] += 1.5` leaves the element a pure `int64|float64`
    // mix with no single C type, and codegen then trips the
    // element/value num_kind guard at run time. Widening it to float
    // makes the program run, and produces byte-for-byte what shedskin
    // gives for the same source -- its typestr.py has the identical
    // special case (`{int_, float_}` -> `float_`) ahead of its
    // "dynamic (sub)type" rejection. `cs->vars` does not reach the
    // element AVar, hence get_element_avar.
    // Guarded on `added_element_var` so this never MATERIALISES one --
    // calling get_element_avar unconditionally perturbs
    // collect_type_confluence program-wide on every pass (see
    // split_container_methods_per_element_cs's note).
    if (cs->added_element_var) annotated += coerce_annotate(get_element_avar(cs));
  }
  // The re-run must re-derive flow from scratch: unlike the
  // monotone-growth reanalyze repairs (field promotion), coercion
  // changes what an existing out computes, which is only legal from a
  // clean slate. That is no longer this function's job -- since
  // ifa/issues/098, analyze_to_convergence clears before EVERY pass, so
  // returning nonzero is sufficient to get the clean slate (and the
  // explicit clear here would have been a redundant second pass over
  // every Var, contour and edge).
  return annotated;
}

// ifa/146 B / ifa/172: the source of a folded global-cell load.
//
// ifa/050 stage 1 resolves a load from a module-level cell to the store
// that dominates it and applies the value with `update_gen` -- a SNAPSHOT,
// deliberately (it is flow-sensitive, and a write-only cell must stay
// unobservable to BOXING). The load therefore has NO backward edge, and any
// walk that asks "where did this value come from" stops at it. Returns the
// store's value when `a` is such a load, so a REACHABILITY walk can cross
// it; type propagation is unchanged. nullptr otherwise.
static AVar *folded_load_source(AVar *a) {
  if (!a || a->backward.n || !if1->callback || !a->var || !a->var->def || !a->contour_is_entry_set) return nullptr;
  PNode *mp = a->var->def;
  if (!mp->code || mp->code->kind != Code_MOVE || !mp->rvals.n) return nullptr;
  AVar *cell = make_AVar(mp->rvals.v[0], (EntrySet *)a->contour);
  AVar *src = nullptr;
  if (cell) (void)if1->callback->provably_constant_load(cell, (EntrySet *)a->contour, mp, &src);
  return src;
}

static void sos_build_demand();
static bool sos_callee_demanded(AVar *av);
static bool sos_atype_dispatch_demanded(AType *t);
static bool sos_dispatch_demanded(AVar *av);

// shedskin's route-4 fan-out cap (`infer.py:1576`) was copied here, removed
// from `split_css_by_defs` on 2026-09-07 (ifa/133) and from
// `split_es_by_call_site` on 2026-09-08 (ifa/143) -- in the second case it
// was capping on the CALLER count while the partition's size is the number
// of distinct assign-set signatures. With no user left, the constant is
// gone too; see ifa/146 for why a count-based cap is the wrong shape.

// The ripeness threshold that used to live here (kCsDefSplitRipe = 3) was
// removed 2026-09-07 with the cap it was paired to. See the note at its
// use site in split_css_by_defs: a finer rung firing RESET the count, so
// on `bh` the rung never acted on the CreationSet that needed it, and on
// `sudoku4` the wait was the difference between compiling and failing.
// Finer-rungs-first survives as the ladder's in-pass ordering.



// ifa/133 step 2: shedskin's `ifa_flow_graph` (infer.py:1715) for one
// container CreationSet.
//
// This is the data the ladder's finer rungs run on, and pyc had no
// equivalent. The two things that make it work, both absent from the
// earlier IFA_DBG_ATTRIB probe:
//
//   - the element's incoming edges are GROUPED by the type being assigned
//     (shedskin's `assignsets`, keyed by merge_simple_types; here the
//     canonical AType pointer serves directly, since ATypes are hash-consed);
//   - the backward walk is FILTERED to nodes carrying this CreationSet
//     (`if t in gx.types[incoming]`), so it stays inside the container's
//     own flow rather than wandering into the value graph.
//
// Measured on ifa/133's reproducer inside a function: each assign set's
// walk terminates on a node that IS a creation point and DOES carry a
// cs_map, so the roots are directly re-pointable and no def-bridge is
// needed. At module scope the roots are neither, for reasons not yet
// characterized (they are not GLOBAL_CONTOUR AVars -- measured); the
// `in_defs` counts below exist to keep that visible.



static void cs_content_avars(CreationSet *cs, Vec<AVar *> &out) {
  if (cs->sym->element && cs->sym->element->var && cs->added_element_var) {
    AVar *e = unique_AVar(cs->sym->element->var, cs);
    if (e) out.add(e);
    // ifa/133: a container has TWO content channels (ifa/104) and HAVING an
    // element channel does not mean the content is IN it. A literal fills
    // `cs->vars` and leaves the element bottom -- deliberately, since that is
    // what `tuple_able()` tests. This returned on the mere EXISTENCE of the
    // element var, so for such a CreationSet the flow graph was built over an
    // empty AVar, produced no paths, and route 4 declined with "flow graph
    // covers none of the defs".
    //
    // Measured on `sudoku3`: cs=1022 is the arity-3 literal contour holding
    // `TRIPLETS` and its three inner lists, its slots are
    // {int64, list, tuple}, its ELEMENT is empty -- and it declines exactly
    // that way 35 times. The demand reaches the rung; the rung looks in the
    // wrong channel.
    //
    // Fall through to the positional vars when the element carries nothing.
    if (!cscontent_enabled() || (e && e->out && e->out->n)) return;
  }
  for (AVar *v : cs->vars)
    if (v && v->out) out.add(v);
}

// CALL-MATCHED BACKWARD WALKS (ifa/156, tictactoe).
//
// The backflow walks below (`build_cs_flow_graph`'s paths and
// `split_owner_of_demanded`'s reach) follow `AVar::backward`, which joins
// a callee's return to EVERY caller's result and a callee's formal to EVERY
// caller's actual. A walk that enters a shared contour through one call's
// return and leaves through its formal therefore reaches the actuals of
// calls it never came from -- a path no execution takes. On tictactoe the
// board's int writes reach `scores`' outer list that way, through the one
// `list.__getitem__` contour both receivers share, so every assign set
// reaches every creation point and no partition can name the parts.
//
// So carry the stack of calls entered. A step from a caller's result back
// to the callee's return (ENTER) pushes that AEdge; a step from a formal
// back to an edge's `filtered` argument (EXIT -- filtered AVars are per
// edge, see get_filtered) must match the top, and pops it. An empty stack
// matches any edge: the walk started inside the callee, so every caller is
// a real one. Anything else that changes contour -- a heap step through a
// CreationSet's member or element, a global, an unrecognized cross-ES link
// -- forgets the stack (any caller again), which can only over-approximate.
// Deep stacks saturate the same way.
//
// PYC_CALLMATCH is a bit set over the three walks, default 5 (1 and 4):
//
//   1  split_owner_of_demanded. tictactoe: the board and `scores` outer
//      lists (one CreationSet, `owner ... groups=1 | 1011 1011`) separate,
//      and three of its 51 coercion warnings go.
//   2  build_cs_flow_graph. NOT on by default, and not because it is wrong:
//      route 4's ESBLOCK rung (find_blocking_es) exists BECAUSE this walk
//      cannot see through a shared contour, and it is what splits that
//      contour. Matched, the walk partitions the CreationSet directly, the
//      shared contour is never split, and its one value formal keeps
//      writing both element types into both halves --
//      tests/listcomp_element_separation{,_startmerged}.py and
//      splitter_mark_type.py then fail with `illegal call argument type
//      ... B`, because `append` stays shared. Turning it on needs the
//      shared contour split some other way first (ifa/156).
//   4  the numeric-mix rung's flow graph (cs_numeric_mix_content, below),
//      with RECEIVER matching on top. Default on: that walk is new, so no
//      rung depends on its blindness.
//
// RECEIVER MATCHING. A walk that steps from a container's content back to a
// value written into it has crossed the heap, and the call stack it carried
// means nothing on the other side. What it does know is WHICH container: the
// content AVar's CreationSet, L. The writer stores through a receiver AVar
// (`x->container`), so a frame {L, receiver} replaces the stack, and an exit
// from the writer's contour is allowed only through a call whose argument at
// the receiver's formal position holds L. The receiver then moves to that
// actual, and the next exit is checked the same way, until the walk reaches
// the contour where the receiver is not a formal (it was allocated there,
// and every caller of that contour is a real one). That is a CreationSet
// membership test on the call's arguments -- type-shaped, not provenance.
// tictactoe and kmeanspp both need it: their outer lists are filled through
// one shared `append` -> `__setitem__` chain, and without it a walk out of
// one list's element returns to every list's comprehension.
static const int kCallMatchOwner = 1, kCallMatchFlowGraph = 2, kCallMatchNumeric = 4;
static int callmatch_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CALLMATCH"); e = v ? atoi(v) : (kCallMatchOwner | kCallMatchNumeric); }
  return e;
}
// A frame is a CALL (e set: the edge entered through its return), a
// RECEIVER (e null, recv set: the container L the walk came out of, and the
// AVar that holds it in the current contour), or a CONTENT frame (e and recv
// null: the walk is inside L's content, having read it). RECEIVER and
// CONTENT frames may carry `objs`, the objects of L the walk is about --
// see heap_pts.
struct CallCtx;
typedef std::vector<std::pair<AVar *, CallCtx *>> ObjVec;  // (creation point, its allocation context)
struct CallCtx {
  CallCtx *up;
  AEdge *e;
  CreationSet *recv_cs;
  AVar *recv;
  const ObjVec *objs;
  int depth;
};
static const int kCallCtxMax = 8;
static CallCtx *callctx_intern(CallCtx *up, AEdge *e, CreationSet *rcs, AVar *r, const ObjVec *objs = nullptr) {
  static std::map<std::tuple<CallCtx *, AEdge *, CreationSet *, AVar *, const ObjVec *>, CallCtx *> interned;
  int d = up ? up->depth + 1 : 1;
  if (d > kCallCtxMax) return nullptr;
  CallCtx *&c = interned[{up, e, rcs, r, objs}];
  if (!c) c = new CallCtx{up, e, rcs, r, objs, d};
  return c;
}
static CallCtx *callctx_push(CallCtx *c, AEdge *e) { return callctx_intern(c, e, nullptr, nullptr); }
static const ObjVec *objvec_intern(ObjVec v) {
  static std::set<ObjVec> interned;
  std::sort(v.begin(), v.end());
  v.erase(std::unique(v.begin(), v.end()), v.end());
  return &*interned.insert(std::move(v)).first;
}
// Edge lookups for the walk, rebuilt when the pass or the contour count
// changes (a split mints contours, and with them edges).
// Hashed, not ordered: both are only ever looked up, and they are rebuilt
// every pass with an entry per edge argument (othello3: 0.4 s a pass as
// std::map, ifa/186).
struct CallIndexRetHash {
  size_t operator()(const std::pair<AVar *, EntrySet *> &k) const {
    return std::hash<void *>()(k.first) * 0x9e3779b97f4a7c15ULL ^ std::hash<void *>()(k.second);
  }
};
struct CallIndex {
  int pass = -1, ness = -1, gen = 0;
  std::unordered_map<AVar *, AEdge *> filtered;                                        // filtered arg -> its edge
  std::unordered_map<std::pair<AVar *, EntrySet *>, AEdge *, CallIndexRetHash> ret;  // (caller result, callee) -> edge
  std::unordered_set<AVar *> ret_callers;                                              // the caller results in `ret`
};
static CallIndex &callindex() {
  static CallIndex ix;
  if (ix.pass == analysis_pass && ix.ness == fa->ess.n) return ix;
  ix.pass = analysis_pass;
  ix.ness = fa->ess.n;
  ++ix.gen;
  ix.filtered.clear();
  ix.ret.clear();
  ix.ret_callers.clear();
  for (EntrySet *es : fa->ess) {
    if (!es) continue;
    auto add = [&](AEdge *e) {
      if (!e || !e->to) return;
      form_Map(MapElemMPositionAVarPair, mp, e->filtered_args) if (mp->value) ix.filtered[mp->value] = e;
      for (AVar *r : e->rets) if (r) {
        ix.ret[{r, e->to}] = e;
        ix.ret_callers.insert(r);
      }
    };
    for (AEdge *e : es->edges) if (e && e->to == es) add(e);
    for (AEdge *e : es->out_edges) add(e);
  }
  return ix;
}
static void callmatch_refused(AVar *a, AVar *x, CallCtx *c, AEdge *here) {
  if (!getenv("IFA_DBG_CALLMATCH")) return;
  EntrySet *in = a->contour_is_entry_set ? (EntrySet *)a->contour : nullptr;
  fprintf(stderr, "[callmatch] REFUSE x=%d a=%d in=%s here=e%d es%d(%s)->es%d", x->id, a->id,
          in && in->fun && in->fun->sym && in->fun->sym->name ? in->fun->sym->name : "?", here->id, here->from->id,
          here->from->fun && here->from->fun->sym && here->from->fun->sym->name ? here->from->fun->sym->name : "?",
          here->to->id);
  if (c->e)
    fprintf(stderr, " top=e%d es%d->es%d\n", c->e->id, c->e->from->id, c->e->to->id);
  else
    fprintf(stderr, " recv cs=%d\n", c->recv_cs->id);
}
// The positions of `es`'s formals that the receiver `r` (an AVar of `es`)
// is derived from, within `es`: the receiver of a store is often a local
// computed from `self` (`tmp = merge_in(self, self)` in `list.append`).
static void recv_formal_positions(EntrySet *es, AVar *r, CreationSet *L, Vec<MPosition *> &out) {
  Vec<AVar *> seen;
  Vec<AVar *> work;
  seen.set_add(r);
  work.add(r);
  for (int i = 0; i < work.n && i < 64; i++)
    for (AVar *y : work.v[i]->backward)
      if (y && y->contour == es && y->out && y->out->type && y->out->type->set_in(L) && seen.set_add(y)) work.add(y);
  form_Map(MapElemMPositionAVarPair, mp, es->args) if (mp->value && seen.set_in(mp->value)) out.add(mp->key);
}
// OBJECTS ON THE HEAP (ifa/156, the enumerate shape).
//
// A receiver frame says WHICH CONTAINER (CreationSet L) the walk came out of,
// and that is not enough when one CreationSet holds the objects of several
// creation points: two functions' `[Point() for ...]` lists in one list
// contour, iterated through `enumerate`. The walk out of one list's element
// then leaves through every list's `append`, which is right for the
// CreationSet and wrong for the object.
//
// So ask the object question: which creation points of L can this receiver
// hold, each with the call context it was allocated under? heap_pts answers
// it with the same matched walk, run backward from the receiver to L's
// defs. A read pushes a CONTENT frame carrying that set; the step into a
// writer then either
//   - resumes the ALLOCATION context, when the writer's receiver is an
//     object allocated in that very contour (enumerate's `(n, x)` tuple is
//     built in a shared `__next__`; which call built THIS tuple is in the
//     set, so the walk leaves `__next__` only through that call), or
//   - carries the set on its receiver frame, and an exit is allowed only
//     into a caller whose receiver can hold one of those objects.
// A creation point is the object's IDENTITY here, which the identity /
// assignment / compatibility table in AGENTS.md allows. The reason to
// split is still only the numeric demand.
//
// Bounded: three levels of nested query, 4000 walk states and 64 objects
// per query, memoized per pass. Past a bound the answer is "any object",
// which can only over-approximate. The memo is per call context, and a
// recursive reader has thousands: once kHeapOverflows contexts of one
// receiver and container passed a bound, the rest of the pass answers "any
// object" for that pair at once (issues/226: 42 pairs asked 40,000 times, 3
// in 4 past the bound, 4000 states each; the analysis did not end).
static const int kHeapDepth = 3, kHeapStates = 4000, kHeapObjs = 64, kHeapOverflows = 16;
static CallCtx *callctx_step(AVar *a, AVar *x, CallCtx *c, bool &ok, int walk);
static bool is_load_result(AVar *a);
static bool av_holds(AVar *y, CreationSet *L) { return y && y->out && y->out->type && y->out->type->set_in(L); }
static bool av_is_def_of(AVar *y, CreationSet *L) {
  return L->defs.set_in(y) && y->cs_map && y->cs_map->get(L->sym) == L;
}
static const ObjVec *heap_pts(AVar *R, CallCtx *C, CreationSet *L) {
  static int depth = 0, gen = -1;
  static std::map<std::tuple<AVar *, CallCtx *, CreationSet *>, const ObjVec *> memo;
  CallIndex &ix = callindex();
  static std::map<std::pair<AVar *, CreationSet *>, int> overflows;
  if (gen != ix.gen) { memo.clear(); overflows.clear(); gen = ix.gen; }
  if (!R || !L || depth >= kHeapDepth) return nullptr;
  auto key = std::make_tuple(R, C, L);
  auto m = memo.find(key);
  if (m != memo.end()) return m->second;
  if (auto o = overflows.find({R, L}); o != overflows.end() && o->second >= kHeapOverflows) return nullptr;
  memo[key] = nullptr;  // a query reached from itself: any object
  ++depth;
  ObjVec out;
  bool overflow = false;
  std::set<std::pair<AVar *, CallCtx *>> seen;
  std::vector<std::pair<AVar *, CallCtx *>> work;
  seen.insert({R, C});
  work.push_back({R, C});
  for (size_t h = 0; h < work.size(); h++) {
    if (work.size() > (size_t)kHeapStates) { overflow = true; break; }
    AVar *y = work[h].first;
    CallCtx *c = work[h].second;
    if (av_is_def_of(y, L)) {
      out.push_back({y, c});
      if (out.size() > (size_t)kHeapObjs) { overflow = true; break; }
    }
    for (AVar *x : y->backward)
      if (av_holds(x, L)) {
        bool ok;
        CallCtx *nc = callctx_step(y, x, c, ok, kCallMatchNumeric);
        if (ok && seen.insert({x, nc}).second) work.push_back({x, nc});
      }
  }
  --depth;
  if (overflow) ++overflows[{R, L}];
  const ObjVec *r = overflow ? nullptr : objvec_intern(out);
  memo[key] = r;
  return r;
}
static bool callctx_compatible(CallCtx *a, CallCtx *b) {
  while (a && b && a->e && b->e) {
    if (a->e != b->e) return false;
    a = a->up;
    b = b->up;
  }
  return true;
}
static bool objs_share_def(const ObjVec *a, const ObjVec *b) {
  if (!a || !b) return true;
  for (auto &x : *a)
    for (auto &y : *b)
      if (x.first == y.first && callctx_compatible(x.second, y.second)) return true;
  return false;
}

// The context after stepping backward from `a` to `x` (x in a->backward).
// Sets `ok` false when the step leaves through the wrong call.
static CallCtx *callctx_step(AVar *a, AVar *x, CallCtx *c, bool &ok, int walk) {
  ok = true;
  if (!(callmatch_enabled() & walk)) return nullptr;
  auto &filtered = callindex().filtered;
  if (x->contour == a->contour) {
    if (x->var && x->var->is_filtered) {
      auto it = filtered.find(x);
      if (it != filtered.end()) {
        AEdge *E = it->second;
        if (!c) return nullptr;
        if (c->e) {
          if (c->e != E) { ok = false; callmatch_refused(a, x, c, E); return nullptr; }
          return c->up;  // EXIT through the call we entered by
        }
        // RECEIVER frame: leave only through a call that passes L where
        // the receiver came in.
        Vec<MPosition *> pos;
        recv_formal_positions(E->to, c->recv, c->recv_cs, pos);
        if (!pos.n) {
          // Allocated inside E->to (directly or via a factory it called).
          // If every known object in c->objs records which call to E->to
          // allocated it, leave only through a matching call.
          if (c->objs && !c->objs->empty() && (walk & kCallMatchNumeric)) {
            bool all_constrained = true, matched = false;
            std::set<CallCtx *> resumed;
            for (auto &o : *c->objs) {
              CallCtx *k = o.second;
              while (k && k->e && k->e->to != E->to) k = k->up;
              if (!k || !k->e) { all_constrained = false; break; }
              if (k->e == E) { matched = true; resumed.insert(k->up); }
            }
            if (all_constrained) {
              if (!matched) {
                ok = false;
                callmatch_refused(a, x, c, E);
                return nullptr;
              }
              return resumed.size() == 1 ? *resumed.begin() : nullptr;
            }
          }
          return nullptr;  // allocated here: every caller is real
        }
        for (MPosition *p : pos) {
          AVar *act = E->args.get(p);
          if (!av_holds(act, c->recv_cs)) continue;
          // ...and, when the walk knows which objects, a receiver that can
          // hold one of them.
          if (c->objs && (walk & kCallMatchNumeric) && !objs_share_def(heap_pts(act, nullptr, c->recv_cs), c->objs))
            continue;
          return callctx_intern(nullptr, nullptr, c->recv_cs, act, c->objs);
        }
        ok = false;
        callmatch_refused(a, x, c, E);
        return nullptr;
      }
    }
    return c;
  }
  // From a filtered argument to the caller's actual: the same call, so the
  // context carries over. (Treating it as an unrecognized contour change
  // dropped every match after the first exit.)
  if (a->var && a->var->is_filtered && filtered.count(a)) return c;
  if (x->contour_is_entry_set && a->contour_is_entry_set) {
    auto &r = callindex().ret;
    EntrySet *to = (EntrySet *)x->contour;
    bool x_is_ret = false;
    for (AVar *cr : to->rets) if (cr == x) x_is_ret = true;
    if (x_is_ret) {
      auto it = r.find({a, to});
      if (it != r.end()) return callctx_push(c, it->second);  // ENTER the callee
      // A return link no current edge backs. Flow links outlive the edge:
      // when an EntrySet is split, its in-edge is re-pointed at the new
      // contour, but the caller result's link to the OLD contour's return
      // stays in `backward` (measured on kmeanspp: e641 es198->es249, split
      // from es85, and av9502 still links es85's return). No execution
      // returns through it.
      if (callindex().ret_callers.count(a)) { ok = false; return nullptr; }
    }
  }
  // A read: from a load's result into the content it read. Which objects
  // of L the receiver can hold, under the context the walk is in.
  if ((walk & kCallMatchNumeric) && is_load_result(a) && !x->contour_is_entry_set && x->contour &&
      x->contour != GLOBAL_CONTOUR) {
    CreationSet *L = (CreationSet *)x->contour;
    return callctx_intern(nullptr, nullptr, L, nullptr, heap_pts(a->container, c, L));
  }
  // Any other step into L's content from inside a frame on L -- `append`'s
  // `merge_in(self, self)` reads the list's content through a primitive,
  // not a load -- is about the same objects.
  if ((walk & kCallMatchNumeric) && c && !c->e && c->objs && a->contour_is_entry_set &&
      !x->contour_is_entry_set && x->contour == c->recv_cs)
    return callctx_intern(nullptr, nullptr, c->recv_cs, nullptr, c->objs);
  // Out of a container's content into the value written there.
  if ((walk & (kCallMatchFlowGraph | kCallMatchNumeric)) && !a->contour_is_entry_set && a->contour &&
      a->contour != GLOBAL_CONTOUR && x->contour_is_entry_set && x->container &&
      x->container->contour == x->contour) {
    // Stepping from a filtered argument directly through a bound-method /
    // closure CreationSet back into its caller contour: keep the caller's
    // active call-edge frame instead of replacing it with an unconstrained
    // RECEIVER frame for the temporary closure.
    if (c && c->e && c->e->to == (EntrySet *)x->contour && ((CreationSet *)a->contour)->sym == sym_closure) return c;
    CreationSet *L = (CreationSet *)a->contour;
    const ObjVec *objs = ((walk & kCallMatchNumeric) && c && !c->e && !c->recv && c->recv_cs == L) ? c->objs : nullptr;
    if (objs) {
      // Where does the writer's receiver come from inside its own contour:
      // an object allocated here, or a formal?
      EntrySet *X = (EntrySet *)x->contour;
      Vec<AVar *> sn, wk;
      sn.set_add(x->container);
      wk.add(x->container);
      bool formal = false;
      std::set<CallCtx *> ctxs;
      bool local_def = false;
      for (int i = 0; i < wk.n && i < 256; i++) {
        AVar *y = wk.v[i];
        if (av_is_def_of(y, L)) {
          local_def = true;
          for (auto &o : *objs) if (o.first == y) ctxs.insert(o.second);
        }
        form_Map(MapElemMPositionAVarPair, mp, X->args) if (mp->value == y) formal = true;
        for (AVar *z : y->backward)
          if (z && z->contour == X && av_holds(z, L) && sn.set_add(z)) wk.add(z);
      }
      if (ctxs.size() == 1) return *ctxs.begin();  // resume the allocation context
      if (ctxs.size() > 1) return nullptr;
      if (local_def && !formal) { ok = false; return nullptr; }  // allocated here, but not one of ours
    }
    return callctx_intern(nullptr, nullptr, L, x->container, objs);
  }
  return nullptr;  // global, or an unrecognized cross-contour step
}

typedef std::vector<std::pair<AVar *, CreationSet *>> AmbiguousReads;
static bool is_load_result(AVar *a);
static CSFlowGraph *build_cs_flow_graph_over(CreationSet *cs, Vec<AVar *> &content, int walk,
                                             AmbiguousReads *reads = nullptr, bool by_channel = false);
CSFlowGraph *build_cs_flow_graph(CreationSet *cs) {
  if (!cs || !cs->sym) return nullptr;
  Vec<AVar *> content;
  cs_content_avars(cs, content);
  return build_cs_flow_graph_over(cs, content, kCallMatchFlowGraph);
}

// The flow graph over a chosen subset of `cs`'s content: the assign sets of
// just the channels a demand names (ifa/156's numeric mix), so a write the
// demand is not about -- an int into `group` beside an int/float `x` --
// does not put both callers on the same key.
// `by_channel`: an assign set is a type written to ONE channel. Without it
// `{v: A, w: B}` and `{v: B, w: A}` are on the same assign sets.
static CSFlowGraph *build_cs_flow_graph_over(CreationSet *cs, Vec<AVar *> &content, int walk,
                                             AmbiguousReads *reads, bool by_channel) {
  if (!cs || !cs->sym || !content.n) return nullptr;
  CSFlowGraph *g = new CSFlowGraph;
  g->cs = cs;
  // --- assign sets: incoming edges of the content, grouped by assigned type
  for (AVar *cv : content) {
    if (!cv || !cv->out) continue;
    const int first_key = by_channel ? g->keys.n : 0;
    for (AVar *b : cv->backward) {
      if (!b || !b->container || !b->out || !b->out->type) continue;
      int gi = -1;
      for (int i = first_key; i < g->keys.n; i++)
        if (g->keys.v[i] == b->out->type) { gi = i; break; }
      if (gi < 0) {
        g->keys.add(b->out->type);
        g->targets.add(new Vec<AVar *>);
        gi = g->keys.n - 1;
      }
      g->targets.v[gi]->set_add(b->container);
    }
  }
  if (!g->keys.n) return nullptr;
  if (walk == kCallMatchNumeric && getenv("IFA_DBG_NUMPATH"))
    for (int i = 0; i < g->keys.n; i++) {
      fprintf(stderr, "[numkey] cs=%d k=%d type=", cs->id, i);
      for (CreationSet *c : g->keys.v[i]->sorted) if (c && c->sym) fprintf(stderr, "%s#%d ", c->sym->name, c->id);
      fprintf(stderr, "targets:");
      for (AVar *t : *g->targets.v[i])
        if (t) {
          EntrySet *te = t->contour_is_entry_set ? (EntrySet *)t->contour : nullptr;
          fprintf(stderr, " av%d(%s)@%s%d", t->id, t->var && t->var->sym && t->var->sym->name ? t->var->sym->name : "-",
                  te && te->fun && te->fun->sym && te->fun->sym->name ? te->fun->sym->name : "?", te ? te->id : -1);
        }
      fprintf(stderr, "\n");
    }
  // --- per assign set: backflow path, and its creation points
  for (int i = 0; i < g->keys.n; i++) {
    Vec<AVar *> *path = new Vec<AVar *>;
    Vec<AVar *> *cps = new Vec<AVar *>;
    // (AVar, call context) pairs: the same AVar reached under two contexts
    // is two walk states, though `path` records it once.
    std::vector<std::pair<AVar *, CallCtx *>> work;
    std::set<std::pair<AVar *, CallCtx *>> seen;
    for (AVar *t : *g->targets.v[i])
      if (t && seen.insert({t, nullptr}).second) {
        path->set_add(t);
        work.push_back({t, nullptr});
      }
    size_t h = 0;
    int steps = 0;
    while (h < work.size() && steps < 200000) {
      AVar *a = work[h].first;
      CallCtx *ctx = work[h].second;
      ++h;
      ++steps;
      // ifa/146 B: cross a folded global-cell load.
      //
      // ifa/050 stage 1 resolves a load from a module-level cell to the
      // store that dominates it and applies the result with `update_gen` --
      // a SNAPSHOT, deliberately, because it is flow-SENSITIVE (the load
      // sees the value at that point) and because leaving the cell without
      // a consumer is what keeps a write-only cell unobservable to BOXING.
      //
      // The cost was paid here: the load then has no backward edge, so this
      // walk stops at it, `cs->defs` and `csites` are disjoint for every
      // global, and route 4 can never apply a partition the demand has
      // already named (tests/two_list_element_separation.py, in_defs=0 with
      // three assign sets).
      //
      // The two are separable, but NOT by turning the snapshot into a flow
      // edge -- that was measured and it loses the flow-sensitivity, which
      // regresses tests/listcomp_element_separation.py. What the WALK needs
      // is REACHABILITY, not type flow. So ask the same callback where the
      // folded value came from and continue from there, leaving type
      // propagation exactly as it was.
      if (AVar *src = folded_load_source(a))
        if (src->out && src->out->type && src->out->type->set_in(cs)) {
          if (seen.insert({src, nullptr}).second) {
            path->set_add(src);
            work.push_back({src, nullptr});
          }
          continue;  // `a` is not a creation point; the store's value is upstream
        }
      if (!a->backward.n) cps->set_add(a);
      for (AVar *x : a->backward)
        if (x && x->out && x->out->type && x->out->type->set_in(cs)) {
          bool ok;
          CallCtx *nc = callctx_step(a, x, ctx, ok, walk);
          if (ok && walk == kCallMatchNumeric && getenv("IFA_DBG_NUMPATH") &&
              !seen.count({x, nc})) {
            EntrySet *xe = x->contour_is_entry_set ? (EntrySet *)x->contour : nullptr;
            fprintf(stderr, "[numpath] cs=%d k=%d av%d(%s) <- av%d(%s) in %s%d ctx=%s%d\n", cs->id, i, a->id,
                    a->var && a->var->sym && a->var->sym->name ? a->var->sym->name : "-", x->id,
                    x->var && x->var->sym && x->var->sym->name ? x->var->sym->name : "-",
                    xe ? (xe->fun && xe->fun->sym && xe->fun->sym->name ? xe->fun->sym->name : "?") : "cs",
                    xe ? xe->id : (x->contour && x->contour != GLOBAL_CONTOUR ? ((CreationSet *)x->contour)->id : -1),
                    !nc ? "-" : nc->e ? "e" : nc->recv ? "recv" : "content", !nc ? 0 : nc->e ? nc->e->id : nc->recv_cs->id);
            if (nc && !nc->e && nc->objs) {
              fprintf(stderr, "[numpath]     objs:");
              for (auto &o : *nc->objs) fprintf(stderr, " av%d@ctx%s", o.first->id, o.second ? (o.second->e ? "E" : "R") : "-");
              fprintf(stderr, "\n");
            } else if (nc && !nc->e)
              fprintf(stderr, "[numpath]     objs: ANY\n");
          }
          if (ok && seen.insert({x, nc}).second) {
            path->set_add(x);
            work.push_back({x, nc});
            // A read out of a receiver that holds several containers of
            // this class: the walk takes every one of them, and nothing on
            // this path says which (see split_es_at_union_origin).
            if (reads && is_load_result(a) && !x->contour_is_entry_set && x->contour &&
                x->contour != GLOBAL_CONTOUR && a->container->out && a->container->out->type) {
              CreationSet *L = (CreationSet *)x->contour;
              int same = 0;
              for (CreationSet *o : a->container->out->type->sorted) if (o && o->sym == L->sym) ++same;
              if (same > 1) reads->push_back({a->container, L});
            }
          }
        }
    }
    g->paths.add(path);
    g->creation_points.add(cps);
    for (AVar *c : *cps) if (c) g->csites.set_add(c);
  }
  // --- allocation sites of this contour reaching no assignment at all
  for (AVar *d : cs->defs)
    if (d && !g->csites.set_in(d)) g->emptycsites.set_add(d);
  return g;
}




// The AVar that carries this CreationSet's demand, for the split ledger.
static AVar *elem_av_for_demand(CreationSet *cs) {
  if (cs && cs->sym && cs->sym->element && cs->sym->element->var && cs->added_element_var)
    return unique_AVar(cs->sym->element->var, cs);
  return cs && cs->vars.n ? cs->vars.v[0] : nullptr;
}

// ifa/133: SPLIT THE ENTRYSET SO THE CREATIONSET SPLIT BECOMES POSSIBLE.
//
// CLAUDE.md states the dependency: "an EntrySet is split SO THAT a
// CreationSet split becomes possible, when a demand test has asked for
// one. An ES split is a means to separate creation points, never a reason
// to create data contours."
//
// This is the case it is for. On `tests/listcomp_element_separation.py`
// under `PYC_CSDCPA1=2`, `cs=1060` holds both comprehension results and
// route 4 declines "1 group: every creation point on the same assign
// sets". The reason is one contour:
//
//     FUNES fun=append contours=3
//       es=60 args= [append#41] [list#1060] [A#1026 B#1027]
//         <- edge=87 from=prune es=50 args= [append#41] [list#1060] [A B]
//         <- edge=86 from=prune es=50 args= [append#41] [list#1060] [A B]
//
// Both comprehensions' appends share `es=60`, because both accumulators
// ARE `list#1060` -- the CreationSet route 4 is trying to split. The
// backflow walk crosses that shared `self`, so every creation point lands
// on every assign set and no key can partition them.
//
// Note what the dump also settles: the two in-edges come from the SAME
// caller contour with IDENTICAL actual types at every position. There is
// nothing type-shaped to split `es=60` on. That is why every attempt that
// keyed on the call site collapsed into a fan (ifa/144's signature,
// partition size = caller count) -- see ifa/133's 2026-09-10 entry.
//
// So the parts are named by the DEMAND'S OWN OBJECTS: the creation points
// of `cs` that each in-edge can reach. Edges reaching the same set of
// creation points share a contour. Partition size is at most the number
// of creation points being separated, never the number of callers, and
// when every edge reaches the same set there is nothing to separate and
// the split is refused.

// Is `a` a formal of `es`?
// ifa/129: how many of an EntrySet's in-edges carry arguments, and the sole
// one when there is exactly one.
static int es_in_edges(EntrySet *es, AEdge **only = nullptr) {
  int n = 0;
  AEdge *first = nullptr;
  if (es)
    for (AEdge *ee : es->edges)
      if (ee && ee->args.n) {
        if (!n) first = ee;
        if (++n > 1) break;
      }
  if (only) *only = (n == 1) ? first : nullptr;
  return n;
}

// ifa/129: walk up the chain of single-caller contours to the first with a
// real choice. A contour with one in-edge cannot be partitioned, so a
// demand that needs its site duplicated has to be answered at the nearest
// caller that actually has alternatives. Nothing is split on the way up --
// the climb only chooses WHICH contour the one split applies to.
static EntrySet *es_climb_to_choice(EntrySet *es, int *hops) {
  *hops = 0;
  for (int i = 0; es && i < 16; i++) {
    AEdge *only = nullptr;
    if (es_in_edges(es, &only) != 1 || !only->from || only->from == es) return es;
    es = only->from;
    ++*hops;
  }
  return es;
}

static bool es_is_formal(EntrySet *es, AVar *a) {
  if (!es || !a) return false;
  form_Map(MapElemMPositionAVarPair, mp, es->args) if (mp->value == a) return true;
  return false;
}

// Backward closure over AVars holding `cs`, optionally treating `stop_es`'s
// FORMALS as terminal. Stopping there is what breaks the circularity when
// starting from a caller's actuals: a shared contour's formal is reachable
// from every caller, so crossing it while asking "which creation points reach
// THIS edge" answers "all of them".
static void cs_backflow(CreationSet *cs, Vec<AVar *> &roots, EntrySet *stop_es, Vec<AVar *> &path) {
  Vec<AVar *> work;
  for (AVar *t : roots) if (t && path.set_add(t)) work.add(t);
  for (int h = 0; h < work.n && h < 100000; h++) {
    AVar *a = work.v[h];
    if (stop_es && a->contour_is_entry_set && (EntrySet *)a->contour == stop_es && es_is_formal(stop_es, a)) continue;
    if (AVar *src = folded_load_source(a))
      if (src->out && src->out->type && src->out->type->set_in(cs)) {
        if (path.set_add(src)) work.add(src);
        continue;
      }
    for (AVar *x : a->backward)
      if (x && x->out && x->out->type && x->out->type->set_in(cs) && path.set_add(x)) work.add(x);
  }
}

// Group `bes`'s in-edges into 2 parts by which `defs` of `cs` reach each
// edge's actuals (coalescing groups 2..n-1 into group 1, per ifa/144's 2-way
// bound). Returns false when `bes` cannot be split into 2 distinct groups.
static bool es_blocking_edge_groups(CreationSet *cs, EntrySet *bes, Vec<AVar *> &defs, Vec<AEdge *> &all_edges,
                                    Vec<Vec<AEdge *> *> &groups, bool *coalesced = nullptr) {
  if (coalesced) *coalesced = false;
  if (!bes || bes->split) return false;
  for (AEdge *e : bes->edges) if (e && e->args.n) all_edges.add(e);
  qsort_by_id(all_edges);
  if (all_edges.n < 2) return false;
  std::vector<std::string> sigs;
  for (AEdge *e : all_edges) {
    Vec<AVar *> roots;
    form_Map(MapElemMPositionAVarPair, mp, e->args) {
      AVar *f = e->filtered_args.get(mp->key);
      AVar *a = f ? f : mp->value;
      if (a && a->out && a->out->type && a->out->type->set_in(cs)) roots.add(a);
    }
    Vec<AVar *> path;
    if (roots.n) cs_backflow(cs, roots, bes, path);
    std::string sig;
    char buf[16];
    for (int i = 0; i < defs.n; i++)
      if (path.set_in(defs.v[i])) { snprintf(buf, sizeof(buf), "%d,", defs.v[i]->id); sig += buf; }
    int gi = -1;
    for (size_t k = 0; k < sigs.size(); k++) if (sigs[k] == sig) { gi = (int)k; break; }
    if (gi < 0) { sigs.push_back(sig); groups.add(new Vec<AEdge *>); gi = (int)sigs.size() - 1; }
    groups.v[gi]->add(e);
  }
  if (groups.n < 2) return false;
  if (groups.n > 2) {
    for (int i = 2; i < groups.n; i++)
      for (AEdge *e : *groups.v[i]) groups.v[1]->add(e);
    groups.n = 2;
    if (coalesced) *coalesced = true;
  }
  return true;
}

// The per-def signature over `g`'s assign sets, computed with `stop_es`
// held terminal. Returns the number of distinct signatures.
//
// This is a PREDICTION, and an optimistic one: holding `stop_es`'s formals
// terminal cuts every path through it, where a real split keeps both copies'
// paths. It is right when the split separates writers (plcfrs:
// `process_edge` es=464 for ChartItem, which route 4 partitions into 3 the
// pass after), and wrong when both copies still feed the one assign set
// (pathlib_glob: `__setitem__` es=820 with `KEY sets=1`). The wrong case is
// caught by its OUTCOME, `esblock_futile` below, not by a better prediction:
// what a split separates can depend on callees it re-derives -- plcfrs's
// ChartItems are allocated in `__new__` contours the split itself mints
// (defs 3 -> 4) -- so no walk over the current graph can answer it. A walk
// that simulated the post-split graph (cd6a26ee) predicted 1 group for 723
// of 724 candidates on plcfrs, refusing the splits it needs.
static int cs_def_groups(CreationSet *cs, CSFlowGraph *g, Vec<AVar *> &defs, EntrySet *stop_es) {
  std::vector<std::string> sig((size_t)defs.n);
  for (int k = 0; k < g->keys.n; k++) {
    Vec<AVar *> path;
    cs_backflow(cs, *g->targets.v[k], stop_es, path);
    for (int i = 0; i < defs.n; i++) sig[(size_t)i] += path.set_in(defs.v[i]) ? '1' : '0';
  }
  int n = 0;
  for (int i = 0; i < defs.n; i++) {
    bool seen = false;
    for (int j = 0; j < i; j++) if (sig[(size_t)j] == sig[(size_t)i]) { seen = true; break; }
    if (!seen) ++n;
  }
  return n;
}

// ESBLOCK's outcome ledger. An ESBLOCK product that
// `merge_equivalent_entry_sets` folds back into a sibling converged to the
// SAME state: the split separated nothing, and the re-derivation is the
// proof. Re-splitting the same contour for the same CreationSet on the next
// pass would mint the same product and lose it to the same merge -- on
// pathlib_glob, `__setitem__` es=820 for list cs=5619, every other pass from
// pass 21 to the cap at 101 (4.7 s of FA -> 16.7 s, a CI timeout). So the
// pair is recorded and `find_blocking_es` skips it. The merge stays right
// (no distinction is observable), and the demand stays live for every
// other candidate contour.
// (esblock_product / esblock_futile are declared above fa_reset.)

static void esblock_note_merge(EntrySet *gone, EntrySet *kept) {
  if (!gone || !kept || esblock_product.empty()) return;
  if (auto it = esblock_product.find(gone); it != esblock_product.end()) {
    auto &dst = esblock_product[kept];
    dst.insert(it->second.begin(), it->second.end());
    esblock_product.erase(it);
  }
  for (auto &kv : esblock_product) {
    std::set<std::pair<CreationSet *, EntrySet *>> updated;
    bool changed = false;
    for (const auto &p : kv.second) {
      if (p.second == gone) {
        updated.insert({p.first, kept});
        changed = true;
      } else {
        updated.insert(p);
      }
    }
    if (changed) kv.second.swap(updated);
  }
  if (auto it = esblock_product.find(kept); it != esblock_product.end()) {
    std::vector<CreationSet *> futile_css;
    for (auto pit = it->second.begin(); pit != it->second.end();) {
      if (pit->second == kept) {
        if (esblock_futile.insert(*pit).second) futile_css.push_back(pit->first);
        pit = it->second.erase(pit);
      } else {
        ++pit;
      }
    }
    if (it->second.empty()) esblock_product.erase(it);
    if (!futile_css.empty() && getenv("IFA_DBG_CSDEFSPLIT")) {
      std::sort(futile_css.begin(), futile_css.end(), [](CreationSet *a, CreationSet *b) { return a->id < b->id; });
      for (CreationSet *fcs : futile_css)
        fprintf(stderr, "[esblock] p=%d cs=%d es=%d FUTILE: product es=%d merged into es=%d\n", analysis_pass, fcs->id,
                kept->id, gone->id, kept->id);
    }
  }
}

static AVar *receiver_formal(AVar *recv) {
  Vec<AVar *> s2, w2;
  s2.set_add(recv);
  w2.add(recv);
  for (int j = 0; j < w2.n && j < 200; j++) {
    AVar *r = w2.v[j];
    if (r->var && r->var->is_formal) return r;
    for (AVar *b : r->backward)
      if (b && b->contour == recv->contour && s2.set_add(b)) w2.add(b);
  }
  return recv;
}

// The contour whose sharing hides the partition: hold its formals terminal
// and the creation points separate. Candidates are only contours that are
// actually ON the walk, actually shared (more than one in-edge), not
// already split, and not already shown futile for `cs`; the test is the
// one that matters -- does removing this contour's sharing make the
// demanded partition visible?
static EntrySet *find_blocking_es(CreationSet *cs, CSFlowGraph *g, Vec<AVar *> &defs, bool dbg) {
  Vec<EntrySet *> cands;
  for (int k = 0; k < g->keys.n; k++)
    for (AVar *a : *g->paths.v[k]) {
      if (!a || !a->contour_is_entry_set) continue;
      EntrySet *aes = (EntrySet *)a->contour;
      if (cands.set_in(aes) || aes->split || !es_is_formal(aes, a)) continue;
      if (esblock_futile.count({cs, aes})) continue;
      int nin = 0;
      for (AEdge *e : aes->edges) if (e && e->args.n && ++nin > 1) break;
      if (nin > 1) cands.set_add(aes);
    }
  Vec<EntrySet *> ordered;
  for (EntrySet *e : cands) if (e) ordered.add(e);
  if (ordered.n > 1)
    qsort(ordered.v, ordered.n, sizeof(ordered[0]), [](const void *x, const void *y) {
      int a = (*(EntrySet *const *)x)->id, b = (*(EntrySet *const *)y)->id;
      return a > b ? 1 : (a < b ? -1 : 0);
    });
  if (dbg) {
    fprintf(stderr, "[esblock] p=%d cs=%d candidates=%d:", analysis_pass, cs->id, ordered.n);
    for (EntrySet *e : ordered)
      fprintf(stderr, " es%d/%s", e->id, (e->fun && e->fun->sym && e->fun->sym->name) ? e->fun->sym->name : "?");
    fprintf(stderr, "\n");
  }
  for (EntrySet *e : ordered) {
    if (cs_def_groups(cs, g, defs, e) < 2) continue;
    Vec<AEdge *> all_edges;
    Vec<Vec<AEdge *> *> groups;
    if (!es_blocking_edge_groups(cs, e, defs, all_edges, groups)) {
      if (dbg && !e->split && all_edges.n >= 2)
        fprintf(stderr, "[esblock] p=%d cs=%d es=%d DECLINED: all %d edge(s) reach the same creation points\n",
                analysis_pass, cs->id, e->id, all_edges.n);
      continue;
    }
    if (dbg)
      fprintf(stderr, "[esblock] p=%d cs=%d BLOCKER es=%d fun=%s\n", analysis_pass, cs->id, e->id,
              (e->fun && e->fun->sym && e->fun->sym->name) ? e->fun->sym->name : "?");
    return e;
  }
  return nullptr;
}

// ifa/133: split the blocking contour, grouping its in-edges by WHICH
// CREATION POINTS of `cs` each one can reach.
//
// Demand decides whether (route 4 was reached on a demand and its key just
// declined); the creation points -- the demand's own objects, the things
// being separated -- name the parts. The partition is bounded by the
// number of creation points, not by the number of callers, so it cannot
// become ifa/144's fan: when every edge reaches the same set there is
// nothing to separate and this refuses.
[[nodiscard]] static int split_blocking_es(CreationSet *cs, EntrySet *bes, Vec<AVar *> &defs, AVar *demand_av,
                                           bool dbg) {
  Vec<AEdge *> all_edges;
  Vec<Vec<AEdge *> *> groups;
  bool coalesced = false;
  if (!es_blocking_edge_groups(cs, bes, defs, all_edges, groups, &coalesced)) {
    if (dbg && bes && !bes->split && all_edges.n >= 2)
      fprintf(stderr, "[esblock] p=%d cs=%d es=%d DECLINED: all %d edge(s) reach the same creation points\n",
              analysis_pass, cs->id, bes->id, all_edges.n);
    return 0;
  }
  if (coalesced && dbg)
    fprintf(stderr, "[esblock] p=%d cs=%d es=%d coalesced to 2 group(s)\n", analysis_pass, cs->id, bes->id);
  ESSplitDecision *dec = new ESSplitDecision;
  dec->av = demand_av;
  dec->es = bes;
  dec->avpos = nullptr;
  dec->fsetters = SPLIT_TYPE;
  dec->fmark = SPLIT_VALUE;
  dec->type_only = false;  // groups differ by creation point, not by type
  dec->all_edges.copy(all_edges);
  for (int i = 1; i < groups.n; i++) dec->groups.add(groups.v[i]);
  if (dbg)
    fprintf(stderr, "[esblock] p=%d cs=%d SPLIT es=%d fun=%s edges=%d -> %d group(s) by creation point\n",
            analysis_pass, cs->id, bes->id, (bes->fun && bes->fun->sym && bes->fun->sym->name) ? bes->fun->sym->name : "?",
            all_edges.n, groups.n);
  log(LOG_SPLITTING, "SPLIT BLOCKING ES es %d edges %d groups %d\n", bes->id, all_edges.n, groups.n);
  cur_split_subkind = "BLOCKING_ES";
  cur_split_demand_cs = cs;
  int r = apply_entry_set_split(dec);
  cur_split_subkind = nullptr;
  cur_split_demand_cs = nullptr;
  if (r)
    for (int i = 1; i < groups.n; i++)
      for (AEdge *e : *groups.v[i])
        if (e && e->to && e->to != bes) esblock_product[e->to].insert({cs, bes});
  return r;
}

// ifa/133 steps 3-4: peel one group of creation points off a CreationSet.
//
// The re-point is `split_css`'s (fa.cc, `v->cs_map->put(cs->sym, new_cs)`),
// which is legal on these nodes because a creation point IS the AVar whose
// cs_map names the CreationSet -- `creation_point` writes both from the same
// variable. A group member without such a cs_map is skipped rather than
// forced: at module scope the walk's roots have none -- CHARACTERIZED
// 2026-09-08, see ifa/146 B: a module-level global's allocation and its
// uses are connected through the global SLOT, not through AVar
// forward/backward edges, so the backflow walk's roots are the LOADS
// (cs_map=0) and never the allocations (cs_map=1). Was (see
// the issue), and inventing a handle for them is exactly the move the issue
// warns against.
// ifa/133 step 6: shedskin's contour REUSE (`classes_nr`, infer.py:1617-1624).
//
// This is the half that can take a contour AWAY. Routes 1 and 3 on their own
// only ever mint for a peeled group, so they split less than wholesale would
// but can never reduce the count -- measured as -45 against route 4's +191.
// shedskin instead consults an index of the class's existing contours, keyed
// on their deduced type-variable types, and MOVES the group onto a matching
// one.
//
// Rebuilt from the CURRENT contours on every call, exactly as
// `ifa_class_types` does (`for dcpa in range(1, cl.dcpa)`, reading each
// contour's types now). ifa/129 step 2b item 1 records why that matters:
// pyc's old `cselem_shape_canon` (deleted) never rebuilt, so an entry that
// drifted kept answering forever. There is no index here to go stale.
//
// Read-only on purpose: only contours that ALREADY have an element AVar are
// considered (`x->added_element_var`), so this never calls the accessor that
// creates one -- the hazard ifa/129 step 1 names for the census probes.
static CreationSet *cs_reuse_contour(CreationSet *cs, AType *want, bool dbg) {
  if (!want || !cs->sym || !cs->sym->element || !cs->sym->element->var) return nullptr;
  int n_cand = 0, n_dead = 0, n_noelem = 0, n_arity = 0, n_mismatch = 0;
  for (CreationSet *x : cs->sym->creators) {
    if (!x || x == cs || x->sym != cs->sym) continue;
    ++n_cand;
    if (!fa->css_set.set_in(x)) { ++n_dead; continue; }
    if (!x->added_element_var) { ++n_noelem; continue; }
    if (cs->sym->abstract_type && x == cs->sym->abstract_type->v[0]) continue;
    // ifa/132: arity is a representation property CreationSet identity must
    // respect, so a contour of a different fixed arity cannot host this group.
    if (cs->static_arity >= 0 && x->static_arity >= 0 && x->static_arity != cs->static_arity &&
        !x->no_static_arity && !cs->no_static_arity) {
      ++n_arity;
      continue;
    }
    AVar *e = unique_AVar(cs->sym->element->var, x);
    if (e && e->out && e->out->type == want) {
      if (dbg) fprintf(stderr, "[csladder] p=%d cs=%d REUSE contour cs=%d\n", analysis_pass, cs->id, x->id);
      return x;
    }
    ++n_mismatch;
  }
  if (dbg)
    fprintf(stderr, "[csreuse] p=%d cs=%d sym=%s cand=%d dead=%d no_elem_var=%d arity=%d elem_mismatch=%d\n",
            analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", n_cand, n_dead, n_noelem, n_arity,
            n_mismatch);
  return nullptr;
}

static CreationSet *cs_peel_group(CreationSet *cs, Vec<AVar *> &group, cchar *route, bool dbg,
                                  CreationSet *join_to = nullptr) {
  Vec<AVar *> movable;
  for (AVar *v : group)
    if (v && v->cs_map && v->cs_map->get(cs->sym) == cs) movable.set_add(v);
  int n_move = movable.set_count();
  // Nothing to move, or moving EVERY def, which is a no-op rename rather
  // than a split.
  if (n_move < 1 || n_move >= cs->defs.set_count()) {
    if (dbg)
      fprintf(stderr, "[csladder] p=%d cs=%d %s DECLINED (movable=%d of defs=%d)\n", analysis_pass, cs->id, route,
              n_move, cs->defs.set_count());
    return nullptr;
  }
  CreationSet *new_cs = join_to;
  if (!new_cs) {
    new_cs = new CreationSet(cs);
    new_cs->split = cs;
    if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
  }
  Vec<AVar *> moved;
  for (AVar *v : movable)
    if (v) {
      v->cs_map->put(cs->sym, new_cs);
      moved.set_add(v);
    }
  Vec<AVar *> new_defs;
  cs->defs.set_difference(moved, new_defs);
  cs->defs.move(new_defs);
  if (html_telemetry_on()) {
    cchar *sk = (route && !strcmp(route, "no_confusion")) ? "LADDER_NO_CONFUSION" : "LADDER_PATH_PARTITION";
    html_record_cs_split(fa, cur_split_stage, sk, cs, new_cs, join_to == nullptr, moved, route, cs, nullptr);
  }
  if (dbg)
    fprintf(stderr, "[csladder] p=%d cs=%d %s %s %d site(s) -> cs=%d\n", analysis_pass, cs->id, route,
            join_to ? "JOIN" : "SPLIT", n_move, new_cs->id);
  log(LOG_SPLITTING, "SPLIT CS LADDER %s cs %d -> %d (%d sites)\n", route, cs->id, new_cs->id, n_move);
  return new_cs;
}

// Route 1 -- shedskin's `ifa_split_no_confusion` (infer.py:1585). A creation
// point lying on exactly ONE assign set is unconfused: everything it feeds
// wants the same element type, so it can be separated with no loss. Those,
// plus the sites that reach no assignment at all (`emptycsites`), are grouped
// by the element type each would produce, and one group is peeled off.
[[nodiscard]] static int cs_ladder_no_confusion(CSFlowGraph *g, bool dbg) {
  CreationSet *cs = g->cs;
  Vec<AType *> gkeys;
  Vec<Vec<AVar *> *> groups;
  for (AVar *c : g->csites) {
    if (!c || g->site_set_count(c) != 1) continue;
    AType *k = nullptr;
    for (int i = 0; i < g->keys.n; i++)
      if (g->paths.v[i]->set_in(c)) { k = g->keys.v[i]; break; }
    int gi = -1;
    for (int i = 0; i < gkeys.n; i++) if (gkeys.v[i] == k) { gi = i; break; }
    if (gi < 0) { gkeys.add(k); groups.add(new Vec<AVar *>); gi = gkeys.n - 1; }
    groups.v[gi]->set_add(c);
  }
  // Sites reaching no assignment share the "bottom element" group -- shedskin
  // folds emptycsites in here for the same reason: they constrain nothing, so
  // they belong with whatever else constrains nothing.
  if (g->emptycsites.set_count()) {
    // Their wanted element type is BOTTOM, not "no key". shedskin gives them
    // `attr_types` with this tvar set to frozenset() and looks that up in
    // classes_nr like any other subtype, so a contour whose element is
    // already empty is a legitimate host. Keying them nullptr made the reuse
    // lookup unreachable for the one group most likely to find a match --
    // measured: on sha the ONLY ladder event was this group, and it minted.
    gkeys.add((csladder_enabled() & 8) ? fa->type_world.bottom_type : nullptr);
    groups.add(new Vec<AVar *>);
    for (AVar *e : g->emptycsites) if (e) groups.v[groups.n - 1]->set_add(e);
  }
  if (groups.n < 2) return 0;  // one group is not a partition
  // Every group is offered, not just the first -- shedskin loops over all of
  // subtype_csites, reusing or minting per group. And a group whose wanted
  // element type ALREADY equals this contour's stays put: that is shedskin's
  // `if attr_types[varnum] == assign_set: others += 1` (infer.py:1608), and
  // without it the rung churns sites between contours that already agree.
  AVar *own = unique_AVar(cs->sym->element->var, cs);
  AType *own_t = (own && own->out) ? own->out->type : nullptr;
  int did = 0;
  for (int i = 0; i < groups.n; i++) {
    if (i > 0 && !(csladder_enabled() & 16)) break;   // bit 16 = all groups
    if (gkeys.v[i] && gkeys.v[i] == own_t) continue;  // already agrees; leave it
    CreationSet *join = ((csladder_enabled() & 4) && gkeys.v[i]) ? cs_reuse_contour(cs, gkeys.v[i], dbg) : nullptr;
    if (cs_peel_group(cs, *groups.v[i], "no_confusion", dbg, join)) did = 1;
  }
  return did;
}

// Route 3 -- shedskin's path partition (infer.py:1571). When every creation
// point is confused (lies on more than one assign set), group them by WHICH
// sets they lie on. Two sites feeding different combinations of element types
// are still distinguishable even though neither is clean.
[[nodiscard]] static int cs_ladder_path_partition(CSFlowGraph *g, bool dbg) {
  CreationSet *cs = g->cs;
  // The signature is the UNION OF THE TYPES across the assign sets this site
  // lies on, which is what shedskin computes:
  //
  //     for p in c.paths: tspaths.update(p)      # p is a set of types
  //     ts = frozenset(tspaths)
  //
  // NOT "which assign sets" by identity. The difference is not cosmetic: keying
  // on identity is strictly finer, so two sites lying on different assign sets
  // whose type unions coincide get separated when shedskin keeps them together.
  // Measured -- the identity version split sudoku3 into a state where
  // `self.squares[row][col]` came out int64 instead of a list, and codegen then
  // segfaulted on the untyped rval (c_type(s=0x0), cg.cc:1083).
  //
  // ATypes are hash-consed, so type_union gives a canonical pointer and the
  // grouping is a pointer compare.
  Vec<AType *> sigs;
  Vec<Vec<AVar *> *> groups;
  for (AVar *c : g->csites) {
    if (!c) continue;
    AType *ts = nullptr;
    for (int k = 0; k < g->keys.n; k++)
      if (g->paths.v[k]->set_in(c)) ts = ts ? type_union(ts, g->keys.v[k]) : g->keys.v[k];
    int gi = -1;
    for (int i = 0; i < sigs.n; i++) if (sigs.v[i] == ts) { gi = i; break; }
    if (gi < 0) { sigs.add(ts); groups.add(new Vec<AVar *>); gi = sigs.n - 1; }
    groups.v[gi]->set_add(c);
  }
  if (groups.n < 2) return 0;
  // shedskin peels only the FIRST group here (`list(prt.values())[0]`), unlike
  // route 1 -- later passes re-derive and take the next. Kept faithful. Reuse
  // still applies: the group's signature IS the element type it wants.
  CreationSet *join = ((csladder_enabled() & 4) && sigs.v[0]) ? cs_reuse_contour(cs, sigs.v[0], dbg) : nullptr;
  return cs_peel_group(cs, *groups.v[0], "path_partition", dbg, join) ? 1 : 0;
}



// Mode 1 -- one contour per caller -- was DELETED 2026-09-08 on the
// author's imperative ("no arbitrary splitting, only demand splitting").
// It was a FAN-OUT, not a separation: partition size = caller count rather
// than the number of distinct element types, which is why it cost contours
// and made plcfrs and sudoku5 worse. `PYC_CSCALLSITE` is now off/on.
//
// What remains: partition the callers BY WHICH ELEMENT TYPE THEY CONTRIBUTE.
// The demand is the irrepresentable union; the assign sets of the
// CSFlowGraph are its parts; and each in-edge is placed by which assign
// set its returned container (`AEdge::rets`, the caller-side result AVars)
// lands on. Two element types give two contours however many callers there
// are, and callers agreeing on the type stay together. That is the call
// site naming the parts of a partition demand already asked for, rather
// than deciding on its own that the parts exist.
[[nodiscard]] static int split_es_by_call_site(EntrySet *es, AVar *demand_av, bool dbg, CSFlowGraph *g = nullptr,
                                               bool by_slot = false) {
  if (!es) return 0;
  if (es->split) {
    if (dbg)
      fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s DECLINED: already split this pass (-> es=%d)\n", analysis_pass,
              es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", es->split->id);
    return 0;
  }
  Vec<AEdge *> all_edges;
  for (AEdge *ee : es->edges) if (ee && ee->args.n) all_edges.add(ee);
  qsort_by_id(all_edges);
  // ifa/143: the cap here USED to be `all_edges.n >= kCsDefSplitMax`, a
  // CALLER-COUNT cap on a partition whose size is the number of distinct
  // assign-set signatures, not the number of callers. A twelve-caller
  // function contributing two element types was refused for a fan-out it
  // would never have produced. Measured on `bh`: 152 of 182 refusals at
  // PYC_CSCALLSITE=2 were this cap. Only "fewer than two edges" is a real
  // reason to decline -- there is then nothing to partition.
  if (all_edges.n < 2) {
    if (dbg)
      fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s DECLINED edges=%d\n", analysis_pass, es->id,
              (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", all_edges.n);
    return 0;
  }
  ESSplitDecision *dec = new ESSplitDecision;
  dec->av = demand_av;
  dec->es = es;
  dec->avpos = nullptr;  // not an argument-position confluence; not ledgered
  dec->fsetters = SPLIT_TYPE;
  dec->fmark = SPLIT_VALUE;
  dec->type_only = false;
  dec->all_edges.copy(all_edges);
  // ifa/143, author's imperative: no arbitrary splitting, only demand
  // splitting. What follows is the ONLY path -- group the in-edges by which
  // assign sets of the demand their returned container reaches, so the
  // demand names the parts and the call site only says which edge belongs
  // to which. Partition size is the number of distinct signatures.
  //
  // The `else` that used to sit below this was a per-caller FAN: one group
  // per edge, partition size = CALLER COUNT. That is the same defect as the
  // deleted PYC_RECVFAN, and this file's own comment on it already said so
  // ("A FAN-OUT, not a separation ... which is why it cost contours and
  // made plcfrs and sudoku5 worse"). It was reachable two ways -- as
  // PYC_CSCALLSITE=1, and, less obviously, as the FALLBACK whenever mode 2
  // had no usable flow graph. Measured on `bh` at mode 2: of three splits,
  // one still came through the fan (`p=3 es=128 fun=reversed`). Deleted.
  //
  // With no fan, PYC_CSCALLSITE collapses to off/on: any nonzero value
  // means demand-driven.
  if (!g || g->keys.n < 2) {
    if (dbg)
      fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s DECLINED: demand names no parts (%s)\n", analysis_pass,
              es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
              g ? "one assign set" : "no flow graph");
    return 0;
  }
  {
    // Signature per edge: the set of assign sets its returned container
    // reaches. Edges with equal signatures share a contour.
    Vec<AEdge *> reps;
    Vec<Vec<AEdge *> *> groups;
    Vec<int> sigs;  // bitmask over assign sets, parallel to reps
    Vec<AEdge *> unnamed;
    for (AEdge *e : all_edges) {
      int sig = 0;
      for (int i = 0; i < g->keys.n && i < 31; i++)
        for (AVar *r : e->rets)
          if (r && g->paths.v[i]->set_in(r)) { sig |= (1 << i); break; }
      if (dbg)
        fprintf(stderr, "[cscallsite]   edge e%d from es%d(%s) sig=%x\n", e->id, e->from ? e->from->id : -1,
                e->from && e->from->fun && e->from->fun->sym && e->from->fun->sym->name ? e->from->fun->sym->name : "?",
                sig);
      // An edge whose container reaches NO assign set (sig 0) contributes
      // nothing to the demand, so the demand names no part for it: it stays
      // in the original contour. Peeling it off as a part of its own was a
      // split no demand asked for, and stage 0 regrouped it by type on the
      // next pass -- a two-pass cycle that never ended (issues/196, the ast
      // deepcopy repro d.py: edge 8206 of `__deepcopy__`, passes 11-103 with
      // zero violations).
      if (!sig) { unnamed.add(e); continue; }
      int gi = -1;
      for (int k = 0; k < sigs.n; k++) if (sigs.v[k] == sig) { gi = k; break; }
      if (gi < 0) { sigs.add(sig); reps.add(e); groups.add(new Vec<AEdge *>); gi = sigs.n - 1; }
      groups.v[gi]->add(e);
    }
    // ifa/231: keyed on (type, member slot), after the types alone gave one
    // signature, the parts are a SWAP: each has a pair the other lacks. An
    // edge whose pairs are a subset of another's brings the same types
    // through fewer slots, so taking it away leaves every slot of the other
    // holding what it held. It stays with the other. Peeled off, the next
    // pass merged it back: ast's deepcopy, 77 edges against 1, every second
    // pass without end (tests/ast_deepcopy_walk_isinstance).
    if (by_slot)
      for (int i = 0; i < groups.n; i++)
        for (int k = 0; k < groups.n; k++)
          if (k != i && sigs.v[i] != sigs.v[k] && (sigs.v[i] & sigs.v[k]) == sigs.v[i]) {
            for (AEdge *e : *groups.v[i]) groups.v[k]->add(e);
            groups.remove_index(i);
            sigs.remove_index(i);
            reps.remove_index(i);
            i = -1;  // the merged-into signature is unchanged; look again
            break;
          }
    if (groups.n) for (AEdge *e : unnamed) groups.v[0]->add(e);
    if (groups.n < 2) {
      if (dbg)
        fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s DECLINED demand: all %d edge(s) one signature\n",
                analysis_pass, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
                all_edges.n);
      return 0;
    }
    // groups[0] keeps the original contour; the rest peel off.
    for (int i = 1; i < groups.n; i++) dec->groups.add(groups.v[i]);
    if (dbg)
      fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s DEMAND-SPLIT edges=%d assignsets=%d -> %d group(s)\n",
              analysis_pass, es->id, (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
              all_edges.n, g->keys.n, groups.n);
  }
  {
    if (dbg)
      fprintf(stderr, "[cscallsite] p=%d es=%d fun=%s SPLIT edges=%d -> %d group(s)\n", analysis_pass, es->id,
              (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", all_edges.n,
              dec->groups.n);
  }
  log(LOG_SPLITTING, "SPLIT ES BY CALL SITE es %d edges %d groups %d\n", es->id, all_edges.n, dec->groups.n);
  cur_split_subkind = "ES_BY_CALL_SITE";
  cur_split_demand_cs = g ? g->cs : nullptr;
  int r = apply_entry_set_split(dec);
  cur_split_subkind = nullptr;
  cur_split_demand_cs = nullptr;
  return r;
}

// RELATED: every class shares one user-defined ancestor (shedskin's
// `lowest_common_parents`), the same intersection the stage-0 hoist takes
// (`union_shares_user_ancestor`). One pair sharing an ancestor is not enough:
// that test called shedskin's {AST nodes, int, str, Logger, CNode, ...}
// element RELATED because `Add` and `Sub` share `ast.operator` (issues/196).
// A builtin or scalar member makes the set unrelated; None is skipped.
bool classes_are_related(Vec<Sym *> &classes) {
  Vec<Sym *> common;
  bool first = true;
  int n = 0;
  for (Sym *c : classes) {
    if (!c || c == sym_nil_type) continue;
    if (c->is_builtin || c->type_kind != Type_RECORD || c->fun || c->num_kind) return false;
    ++n;
    Vec<Sym *> mine;
    mine.add(c);
    user_ancestors(c, mine);
    if (first) {
      common.move(mine);
      first = false;
      continue;
    }
    Vec<Sym *> keep;
    for (Sym *a : common) if (mine.in(a)) keep.add(a);
    common.move(keep);
    if (!common.n) return false;
  }
  return n >= 2 && common.n > 0;
}



static bool elem_irrepresentable(AVar *elem) {
  if (!elem || !elem->out) return false;
  // A {container-or-class, scalar} union: pyc does not box, so it has no
  // representation (issues/018, and the message
  // `cg_fail_unrepresentable_container_union` emits downstream).
  // Two distinct non-numeric basics, e.g. {int64, str}.
  //
  // ifa/156, author's directive 2026-09-15: SPLIT int FROM float WHERE
  // POSSIBLE, COERCE ONLY AS A LAST RESORT -- because coercion is a semantic
  // deviation (pyc prints `1.0` where CPython prints `1`), so splitting is
  // the CORRECT answer and coercion the lossy fallback.
  //
  // `!all_num` is the exclusion that stands in the way, and dropping it was
  // TRIED and is not enough: measured on `fysphun` and `softrender`, offering
  // a pure numeric mix here changes nothing, because ~96% of coercion's
  // targets are ENTRYSET-contoured locals and formals (fysphun 283 ES / 15
  // CS, softrender 513 ES / 15 CS) and this predicate only ever sees
  // CreationSets. See ifa/156 for what the directive actually needs.
  return atype_repr(elem->out).element_irrepresentable();
}




// ifa/154: BOTH content channels, ungated. A container has two (ifa/104):
// the generic element, and the per-index positional slots a literal fills.
// `cs_content_avars` returns the element and only falls through to the slots
// when `PYC_CSCONTENT` is on -- which defaults to 0, so for an arity-N
// literal with an empty element it yields NOTHING.
//
// ifa/152's backtrack asks "does this CreationSet SUPPLY one of the offending
// types", and that question has to see whichever channel actually holds the
// content. Measured on `bh`: the walk reached `cs=1197` (an arity-1 literal,
// 5 creation points, slot holding `str`) 256 times and rejected it every time
// as "supplies none", because its str sits in `vars[0]` and the element is
// empty. That `str` is what reaches `Body`'s list and produces the 17
// blind casts.
//
// Deliberately NOT a change to `cs_content_avars`: its gate governs the CS
// FLOW GRAPH's content key, which is a different question with its own
// measured default.
static void cs_content_avars_both(CreationSet *cs, Vec<AVar *> &out) {
  if (!cs || !cs->sym) return;
  if (cs->sym->element && cs->sym->element->var && cs->added_element_var)
    if (AVar *e = unique_AVar(cs->sym->element->var, cs)) out.add(e);
  for (AVar *v : cs->vars)
    if (v && v->out) out.add(v);
}

// ifa/152: how many CreationSets the backtrack nominated this pass, and the
// previous pass's count. A nominated split re-derives types from bottom, so
// the violation count RISES before it falls and the NEXT pass looks
// non-improving to the stall guard -- which then stops the analysis while
// the repair is still progressing. Measured on `quameon`: the guard trips at
// pass 40 with 34 violations where the baseline runs to 80 and reaches 0;
// raising IFA_STALL_LIMIT alone makes the flag arm reach 0 violations at the
// same pass count. This is the shape `PYC_STALL_REANALYZE` already names for
// frontend-requested passes ("the violation count rises before it falls,
// measured 44 -> 325 -> 52"), so it gets the same treatment.
static int bt_noms_this_pass = 0;
static int bt_noms_last_pass = 0;
// pyc issues/225: the nominations themselves, this pass and last. The grace
// is for a repair in flight, and a repair in flight changes something. A
// pass that nominates exactly what the previous one did AND leaves the
// violation count where it was is a fixed point of the splitter, not a
// settling: ast.walk over every node with `kind(node)` nominated on nearly
// every pass and sat on plateaus of 3, 166 and 28 violations for 15-40
// passes each, to the pass cap, with the guard suspended throughout.
// Repeating a nomination is NOT itself futile: collections_dict_subclasses
// re-nominates the same ~7 CreationSets each pass while its violations
// drift (697 -> 750) and then fall to 0 at pass 45.
static Vec<CreationSet *> bt_noms_set_this, bt_noms_set_last;
static int bt_noms_prev_v = -1;
// Everything nominated since the violation count last moved. The repeats
// are not one set but a CYCLE: on ast.walk's plateaus the nominations
// alternate between two sets (2 and 5 CreationSets, 3 and 4) with the
// count unchanged, so comparing with the previous pass alone misses them.
static Vec<CreationSet *> bt_noms_plateau;
// The number of creation points that still MAP to `cs`. `cs->defs` keeps
// entries a finer rung has since routed elsewhere, so its raw count overstates
// what route 4 has to partition -- the same filter route 4's own loop applies.
static int cs_live_defs(CreationSet *cs) {
  int n = 0;
  for (AVar *d : cs->defs)
    if (d && d->cs_map && cs->sym && d->cs_map->get(cs->sym) == cs) ++n;
  return n;
}
static bool cs_elem_irrepresentable(CreationSet *cs) {
  if (!cs || !cs->sym) return false;
  if (cs->sym->element && cs->sym->element->var && cs->added_element_var)
    if (elem_irrepresentable(unique_AVar(cs->sym->element->var, cs))) return true;
  // ifa/133: PYC_CSSLOTDEMAND also asked the per-index positional slots
  // (`sudoku3`'s TRIPLETS). Measured, it fixed nothing, cost +575
  // EntrySets / +2804 CreationSets on the programs that still compiled,
  // and made plcfrs time out (sweep
  // check__PYC_CSSLOTDEMAND_1__e254f017+dcb2b1b0); deleted by ifa/146.
  return false;
}



// ifa/074 option 0b: THE OWNER LIFT -- setter splitting through a
// container's own containers.
//
// A demanded CS `I` (irrepresentable content) whose own creation points
// cannot be partitioned may be merged because its OWNER is: a dict keeps
// its content in `_keys` / `_vals` lists, and when every dict shares one
// CS, `dict.__init__` has one contour, each list literal one creation
// point, and every writer reaches every def. The dict itself never sees a
// demand -- its fields each hold one (representable) list CS.
//
// So lift the partition: walk each assign set of `I` backward from the
// written container, and where the walk meets the RESULT of a member load
// (`self._vals`), continue from the load's RECEIVER rather than through
// the member AVar, which is one node shared by every owner. Follow the
// receiver back to the owner's creation points, and partition the owner's
// defs by which assign sets reach them.
//
// The demand on `I` decides WHETHER to split; ownership only decides
// WHICH contour (ifa/146's two-question test). ifa/152's backtrack follows
// value flow to SUPPLIERS; this follows containment to OWNERS.
static int csowner_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CSOWNER"); e = v ? atoi(v) : 1; }
  return e;
}
// A READ out of another object: a member load (`self._vals`) or an element
// read (`self._vals[i]`). Both record the object read from as `container`.
static bool is_load_result(AVar *a) {
  return a && a->container && a->contour_is_entry_set && a->var && a->var->def && a->var->def->prim &&
         (a->var->def->prim->index == P_prim_period || a->var->def->prim->index == P_prim_index_object);
}
// ifa/156: BACKTRACK A RECEIVER UNION TO WHERE IT FORMS.
//
// When the numeric rung's callers all land on the same assign sets, the
// usual reason is a read through a receiver holding several containers of
// one class. kmeanspp: `lloyd` loops over both `points` and
// `cluster_centers`, both loops share one list-iterator contour, so
// `__next__` hands `__getitem__` a `self` of {points, centres}, and the walk
// out of `cc.x = 0` reads BOTH lists' elements -- and from the points list
// back to `generate_points`. The lists themselves are separate contours;
// what merges them is the receiver.
//
// The union is not a demand by itself (two lists of Points are
// representable). It is on the path of one, which is what makes it the
// confluence: backtrack from the receiver over AVars still holding at least
// two of those containers, and stop at the nearest FORMAL whose callers pass
// different subsets of them. Split that contour by the subset each caller
// passes. The parts are named by CreationSet membership of the arguments --
// type-shaped -- and bounded at two, as the other ES rungs are.
[[nodiscard]] static int split_es_at_union_origin(CreationSet *cs, AmbiguousReads &reads, AVar *demand_av,
                                                  bool dbg) {
  for (auto &rd : reads) {
    AVar *R = rd.first;
    CreationSet *L = rd.second;
    Vec<CreationSet *> Ls;
    for (CreationSet *o : R->out->type->sorted) if (o && o->sym == L->sym) Ls.add(o);
    auto holds = [&](AVar *y) {
      if (!y || !y->out || !y->out->type) return 0;
      int n = 0;
      for (CreationSet *o : Ls) if (y->out->type->set_in(o)) ++n;
      return n;
    };
    Vec<AVar *> seen, work;
    seen.set_add(R);
    work.add(R);
    for (int i = 0; i < work.n && i < 20000; i++) {
      AVar *y = work.v[i];
      if (y->contour_is_entry_set) {
        EntrySet *es = (EntrySet *)y->contour;
        MPosition *pos = nullptr;
        form_Map(MapElemMPositionAVarPair, mp, es->args) if (mp->value == y) { pos = mp->key; break; }
        if (pos && !es->split) {
          Vec<AEdge *> all_edges;
          for (AEdge *e : es->edges) if (e && e->args.n) all_edges.add(e);
          qsort_by_id(all_edges);
          Vec<Vec<AEdge *> *> groups;
          Vec<int> sigs;
          for (AEdge *e : all_edges) {
            // Which of the containers this caller can pass on its own: the
            // creation points its actual reaches with THIS contour held
            // terminal. Its own return must not count, or a union that
            // feeds itself -- a comprehension's accumulator is `append`'s
            // return, so both callers' actuals already hold both lists --
            // makes every caller look alike.
            AVar *act = e->args.get(pos);
            int sig = 0;
            {
              Vec<AVar *> s2, w2;
              if (act) { s2.set_add(act); w2.add(act); }
              for (int j = 0; j < w2.n && j < 20000; j++) {
                AVar *z = w2.v[j];
                for (int k = 0; k < Ls.n && k < 31; k++)
                  if (Ls.v[k]->defs.set_in(z) && z->cs_map && z->cs_map->get(Ls.v[k]->sym) == Ls.v[k]) sig |= 1 << k;
                for (AVar *zz : z->backward)
                  if (zz && zz->contour != es && holds(zz) >= 1 && s2.set_add(zz)) w2.add(zz);
              }
            }
            if (getenv("IFA_DBG_CSUNION"))
              fprintf(stderr, "[csunion]   formal av%d es%d edge e%d from es%d act=av%d sig=%x\n", y->id, es->id, e->id,
                      e->from ? e->from->id : -1, act ? act->id : -1, sig);
            int gi = -1;
            for (int k = 0; k < sigs.n; k++) if (sigs.v[k] == sig) { gi = k; break; }
            if (gi < 0) { sigs.add(sig); groups.add(new Vec<AEdge *>); gi = sigs.n - 1; }
            groups.v[gi]->add(e);
          }
          if (groups.n >= 2) {
            for (int g = 2; g < groups.n; g++)
              for (AEdge *e : *groups.v[g]) groups.v[1]->add(e);
            groups.n = 2;
            ESSplitDecision *dec = new ESSplitDecision;
            dec->av = demand_av;
            dec->es = es;
            dec->avpos = nullptr;
            dec->fsetters = SPLIT_TYPE;
            dec->fmark = SPLIT_VALUE;
            dec->all_edges.copy(all_edges);
            dec->groups.add(groups.v[1]);
            if (dbg)
              fprintf(stderr, "[csunion] p=%d cs=%d receiver av%d holds %d x %s -> SPLIT es=%d fun=%s edges=%d\n",
                      analysis_pass, cs->id, R->id, Ls.n, L->sym->name ? L->sym->name : "?", es->id,
                      es->fun && es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?", all_edges.n);
            log(LOG_SPLITTING, "SPLIT ES AT UNION ORIGIN es %d edges %d\n", es->id, all_edges.n);
            if (apply_entry_set_split(dec)) return 1;
          }
        }
      }
      for (AVar *x : y->backward)
        if (holds(x) >= 2 && seen.set_add(x)) work.add(x);
    }
    if (getenv("IFA_DBG_CSUNION"))
      for (AVar *y : work) {
        EntrySet *ye = y->contour_is_entry_set ? (EntrySet *)y->contour : nullptr;
        bool formal = false;
        if (ye) form_Map(MapElemMPositionAVarPair, mp, ye->args) if (mp->value == y) formal = true;
        fprintf(stderr, "[csunion]   av%d(%s) %s%d%s%s back=%d\n", y->id,
                y->var && y->var->sym && y->var->sym->name ? y->var->sym->name : "-",
                ye ? (ye->fun && ye->fun->sym && ye->fun->sym->name ? ye->fun->sym->name : "?") : "cs",
                ye ? ye->id : (y->contour && y->contour != GLOBAL_CONTOUR ? ((CreationSet *)y->contour)->id : -1),
                formal ? " FORMAL" : "", ye && ye->split ? " (es split)" : "", y->backward.n);
      }
    if (dbg)
      fprintf(stderr, "[csunion] p=%d cs=%d receiver av%d holds %d x %s: no formal separates them (%d visited)\n",
              analysis_pass, cs->id, R->id, Ls.n, L->sym->name ? L->sym->name : "?", work.n);
  }
  return 0;
}

// ifa/156: SPLIT int FROM float WHERE POSSIBLE, COERCE ONLY AS A LAST RESORT.
//
// The content channels of `cs` that are written both an integer and a float.
// That is the coercion demand: pyc cannot hold both in one slot, so either
// the contour separates them or numeric coercion widens the int, which
// deviates from CPython (`1.0` for `1`). It is read off the WRITERS, not
// the channel: by the time the split stages run, coercion has already
// widened the channel itself to float64 (fa_coerce_numeric_confluences), so
// asking the channel's type finds no mix.
//
// The writers' types are the converged types of this pass, so this is a
// level question asked at quiescence, not the event of a union forming.
static int csnumsplit_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CSNUMSPLIT"); e = v ? atoi(v) : 1; }
  return e;
}
static void cs_numeric_mix_content(CreationSet *cs, Vec<AVar *> &out) {
  Vec<AVar *> content;
  cs_content_avars(cs, content);
  for (AVar *cv : content) {
    if (!cv) continue;
    // Only a PURE numeric mix: writers that are int or float and nothing
    // else. A channel that also takes a str, a tuple or a class is a
    // different (and earlier) demand -- measured on go at pass 0, Board's
    // `color` had writers {None, tuple, UCTNode, int, float, str, Square}
    // from start-merged imprecision, and splitting Board's `__new__` on it
    // left int/float unions in ES formals that coercion cannot repair
    // (`'self' has mixed basic types`).
    bool has_int = false, has_float = false, other = false;
    for (AVar *b : cv->backward) {
      if (!b || !b->out) continue;
      for (CreationSet *c : *b->out) {
        if (!c || !c->sym) continue;
        Sym *bt = c->sym->type ? to_basic_type(c->sym->type) : nullptr;
        if (bt && bt->num_kind == IF1_NUM_KIND_FLOAT) has_float = true;
        else if (bt && (bt->num_kind == IF1_NUM_KIND_INT || bt->num_kind == IF1_NUM_KIND_UINT)) has_int = true;
        else other = true;
      }
    }
    if (has_int && has_float && !other) out.add(cv);
    if (getenv("IFA_DBG_CSNUMMIX") && cv->var && cv->var->sym) {
      fprintf(stderr, "[csnummix] cs=%d sym=%s var=%s int=%d float=%d writers:", cs->id,
              cs->sym->name ? cs->sym->name : "?", cv->var->sym->name ? cv->var->sym->name : "?", has_int, has_float);
      for (AVar *b : cv->backward)
        if (b && b->out)
          for (CreationSet *c : *b->out)
            if (c && c->sym) fprintf(stderr, " %s%s", c->sym->name ? c->sym->name : "?", b->container ? "" : "(nc)");
      fprintf(stderr, "\n");
    }
  }
}

// issues/196 WORKAROUND (PYC_CSOWNER_DEFS1_UNGATED=1, off by default): runs
// the one-creation-point owner branch (allow_defs1) whether or not a higher
// stage acted this pass. It breaks tests/collections_more.py; its removal is
// recorded in issues/196.
static int ungated_mode() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CSOWNER_DEFS1_UNGATED"); e = v ? atoi(v) : 0; }
  return e;
}
// ifa/231: the member slots crossed from an owner down to the demanded
// container, innermost first: `_vals`, or `_vals` then `fa` for a dict held
// in a field. Interned per walk, so equal chains are one pointer.
struct SlotChain {
  Sym *slot;
  SlotChain *inner;
  int id;
};
// `chain` false: the key is the innermost slot only. True: the whole chain.
// `deep` is set when an owner's owner was reached, where the two differ.
static int split_owner_of_demanded(CreationSet *I, bool dbg, bool allow_defs1, bool chain, bool *deep) {
  if (!I || !I->sym) return 0;
  if (ungated_mode()) allow_defs1 = true;
  Vec<AVar *> all_c, content;
  cs_content_avars_both(I, all_c);
  for (AVar *c : all_c) {
    if (!c || !c->out) continue;
    ATypeRepr r = atype_repr(c->out);
    if (r.irrepresentable() || r.element_irrepresentable() || r.nil_numeric_irrepresentable() ||
        (allow_defs1 && sos_dispatch_demanded(c)))
      content.add(c);
  }
  if (!content.n) cs_content_avars(I, content);
  if (!content.n) return 0;
  // Assign sets of I: keyed by assigned type, targets = written containers.
  Vec<AType *> keys;
  Vec<Vec<AVar *> *> targets;
  for (AVar *cv : content) {
    if (!cv) continue;
    for (AVar *b : cv->backward) {
      if (!b || !b->container || !b->out || !b->out->type) continue;
      int gi = -1;
      for (int i = 0; i < keys.n; i++)
        if (keys.v[i] == b->out->type) { gi = i; break; }
      if (gi < 0) { keys.add(b->out->type); targets.add(new Vec<AVar *>); gi = keys.n - 1; }
      targets.v[gi]->set_add(b->container);
    }
  }
  if (keys.n < 2) {
    if (dbg) fprintf(stderr, "[csowner] p=%d cs=%d sym=%s keys=%d (need 2)\n", analysis_pass, I->id,
                     I->sym->name ? I->sym->name : "?", keys.n);
    return 0;
  }
  // Per assign set, walk backward carrying the CS being tracked. Values of
  // the tracked CS are followed; at a READ out of another object the walk
  // crosses to that object and tracks ITS CreationSets instead -- never
  // through the shared member/element AVar. A def of a tracked owner is
  // recorded as reached. At most kMaxLift crossings: owner of owner of ...
  const int kMaxLift = 4;
  std::vector<std::map<CreationSet *, std::set<AVar *>>> reach((size_t)keys.n);
  std::map<CreationSet *, std::map<std::pair<int, SlotChain *>, std::set<AVar *>>> slot_reach;
  std::vector<std::map<CreationSet *, Vec<AVar *> *>> owner_paths((size_t)keys.n);
  std::map<CreationSet *, std::map<std::pair<int, SlotChain *>, Vec<AVar *> *>> slot_paths;  // the same, by member slot
  std::map<CreationSet *, int> owner_depth;
  std::map<std::pair<Sym *, SlotChain *>, SlotChain *> slot_interned;
  auto slot_chain = [&](Sym *slot, SlotChain *inner) {
    SlotChain *&c = slot_interned[{slot, inner}];
    if (!c) c = new SlotChain{slot, inner, (int)slot_interned.size()};
    return c;
  };
  for (int k = 0; k < keys.n; k++) {
    struct Item { AVar *a; CreationSet *track; int depth; CallCtx *ctx; SlotChain *slot; };
    std::vector<Item> work;
    std::set<std::tuple<AVar *, CreationSet *, CallCtx *, SlotChain *>> seen;
    for (AVar *t : *targets.v[k])
      if (t && seen.insert({t, I, nullptr, nullptr}).second) work.push_back({t, I, 0, nullptr, nullptr});
    for (size_t h = 0; h < work.size() && h < 400000; h++) {
      Item it = work[h];
      AVar *a = it.a;
      CreationSet *tr = it.track;
      if (tr != I) {
        if (allow_defs1) {
          Vec<AVar *> *&op = owner_paths[(size_t)k][tr];
          if (!op) op = new Vec<AVar *>;
          op->set_add(a);
          if (it.slot) {
            Vec<AVar *> *&sp = slot_paths[tr][{k, it.slot}];
            if (!sp) sp = new Vec<AVar *>;
            sp->set_add(a);
          }
        }
        if (a->cs_map && a->cs_map->get(tr->sym) == tr && tr->defs.set_in(a)) {
          reach[(size_t)k][tr].insert(a);
          if (allow_defs1 && it.slot) slot_reach[tr][{k, it.slot}].insert(a);
          auto od = owner_depth.find(tr);
          if (od == owner_depth.end() || od->second > it.depth) owner_depth[tr] = it.depth;
        }
      }
      if (is_load_result(a)) {
        // Skip closures entirely -- they have internal structure that shouldn't
        // be crossed when lifting demands through containment.
        if (a->container && a->container->out && a->container->out->type) {
          bool has_closure = false;
          for (CreationSet *cs : a->container->out->type->sorted)
            if (cs && cs->sym == sym_closure) { has_closure = true; break; }
          if (!has_closure && it.depth < kMaxLift) {
            SlotChain *nslot = it.slot;
            if (it.depth && deep) *deep = true;
            if (allow_defs1 && (chain || it.depth == 0) && a->var && a->var->def && a->var->def->prim &&
                a->var->def->prim->index == P_prim_period && a->var->def->rvals.n > 3 && a->var->def->rvals[3])
              nslot = slot_chain(a->var->def->rvals[3]->sym, it.slot);
            for (CreationSet *O : a->container->out->type->sorted)
              if (O && O->sym && O != I && O->sym != sym_closure && fa->css_set.set_in(O) &&
                  seen.insert({a->container, O, it.ctx, nslot}).second)
                work.push_back({a->container, O, it.depth + 1, it.ctx, nslot});
          }
        }
        // At depth 0 (tracking I), never cross through I's shared owner member.
        // At depth > 0 (tracking an owner tr != I) under higher_stages_idle,
        // also follow a->backward so that if tr's own outer owner (e.g. an
        // already-split defaultdict or closure) has distinct member AVars per
        // contour, the walk reaches tr's distinct defs instead of jumping over tr.
        if (!(allow_defs1 && tr != I)) continue;
      }
      for (AVar *x : a->backward)
        if (x && x->out && x->out->type && x->out->type->set_in(tr)) {
          bool ok;
          CallCtx *nc = callctx_step(a, x, it.ctx, ok, kCallMatchOwner);
          if (ok && seen.insert({x, tr, nc, it.slot}).second) work.push_back({x, tr, it.depth, nc, it.slot});
        }
    }
  }
  // Choose the NEAREST owner whose defs the assign sets actually separate.
  std::vector<std::pair<int, CreationSet *>> cands;
  for (auto &od : owner_depth)
    if (cs_live_defs(od.first) >= 2) cands.push_back({od.second, od.first});
  std::sort(cands.begin(), cands.end(), [](const std::pair<int, CreationSet *> &x, const std::pair<int, CreationSet *> &y) {
    return x.first != y.first ? x.first < y.first : x.second->id < y.second->id;
  });
  for (auto &c : cands) {
    CreationSet *O = c.second;
    Vec<AVar *> defs;
    for (AVar *d : O->defs)
      if (d && d->cs_map && d->cs_map->get(O->sym) == O) defs.add(d);
    qsort_by_id(defs);
    std::vector<std::string> sig((size_t)defs.n);
    for (int i = 0; i < defs.n; i++)
      for (int k = 0; k < keys.n; k++) {
        auto rit = reach[(size_t)k].find(O);
        sig[(size_t)i] += (rit != reach[(size_t)k].end() && rit->second.count(defs.v[i])) ? '1' : '0';
      }
    std::vector<int> gid((size_t)defs.n, -1);
    int ngroups = 0;
    auto regroup_owner = [&]() {
      for (size_t i = 0; i < gid.size(); i++) gid[i] = -1;
      ngroups = 0;
      for (int i = 0; i < defs.n; i++) {
        for (int j = 0; j < i; j++)
          if (sig[(size_t)j] == sig[(size_t)i]) { gid[(size_t)i] = gid[(size_t)j]; break; }
        if (gid[(size_t)i] < 0) gid[(size_t)i] = ngroups++;
      }
    };
    regroup_owner();
    // ifa/196: if flat type keys collapse to 1 group (e.g. symmetric swapped
    // dicts `dict[str, int]` and `dict[int, str]` whose `_keys` and `_vals`
    // share one list CS), key on (type, member-slot) so `(_keys, str)` and
    // `(_vals, str)` remain distinct.
    if (ngroups < 2 && allow_defs1) {
      auto sit = slot_reach.find(O);
      if (sit != slot_reach.end() && sit->second.size() >= 2) {
        std::vector<std::pair<int, SlotChain *>> skeys;
        for (auto &kv : sit->second) skeys.push_back(kv.first);
        std::sort(skeys.begin(), skeys.end(), [](const std::pair<int, SlotChain *> &x, const std::pair<int, SlotChain *> &y) {
          return x.first != y.first ? x.first < y.first : x.second->id < y.second->id;
        });
        std::vector<std::string> ssig((size_t)defs.n);
        for (int i = 0; i < defs.n; i++)
          for (auto &sk : skeys)
            ssig[(size_t)i] += sit->second[sk].count(defs.v[i]) ? '1' : '0';
        sig.swap(ssig);
        regroup_owner();
        if (ngroups < 2) {
          sig.swap(ssig);
          regroup_owner();
        }
      }
    }
    if (dbg) {
      fprintf(stderr, "[csowner] p=%d cs=%d sym=%s keys=%d -> owner cs=%d sym=%s depth=%d defs=%d groups=%d |",
              analysis_pass, I->id, I->sym->name ? I->sym->name : "?", keys.n, O->id,
              O->sym->name ? O->sym->name : "?", c.first, defs.n, ngroups);
      for (int i = 0; i < defs.n; i++) fprintf(stderr, " %s", sig[(size_t)i].c_str());
      fprintf(stderr, "\n");
    }
    if (ngroups < 2) continue;
    std::vector<CreationSet *> gcs((size_t)ngroups, nullptr);
    gcs[(size_t)gid[0]] = O;
    Vec<AVar *> moved;
    for (int i = 0; i < defs.n; i++) {
      if (gcs[(size_t)gid[(size_t)i]] == O) continue;
      if (!gcs[(size_t)gid[(size_t)i]]) {
        CreationSet *ncs = new CreationSet(O);
        ncs->split = O;
        if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
        gcs[(size_t)gid[(size_t)i]] = ncs;
      }
      defs.v[i]->cs_map->put(O->sym, gcs[(size_t)gid[(size_t)i]]);
      moved.set_add(defs.v[i]);
      log(LOG_SPLITTING, "SPLIT CS BY OWNER %d %s -> %d (for demanded cs %d)\n", O->id,
          O->sym->name ? O->sym->name : "", gcs[(size_t)gid[(size_t)i]]->id, I->id);
    }
    if (!moved.n) continue;
    Vec<AVar *> new_defs;
    O->defs.set_difference(moved, new_defs);
    O->defs.move(new_defs);
    if (html_telemetry_on()) {
      for (int g = 0; g < ngroups; g++) {
        if (!gcs[(size_t)g] || gcs[(size_t)g] == O) continue;
        Vec<AVar *> g_defs;
        cchar *g_sig = nullptr;
        for (int i = 0; i < defs.n; i++) {
          if (gid[(size_t)i] == g) {
            g_defs.add(defs.v[i]);
            if (!g_sig) g_sig = sig[(size_t)i].c_str();
          }
        }
        html_record_cs_split(fa, cur_split_stage, "OWNER_OF_DEMANDED", O, gcs[(size_t)g], true, g_defs, g_sig, I, nullptr);
      }
    }
    return 1;
  }
  // ifa/196: if no defs>=2 owner separated I, climb a defs==1 owner's factory
  // contour (`es_climb_to_choice` + `split_es_by_call_site`) using the assign
  // sets of I that reached O (e.g. Holder.__new__ in splitter_setter_of_setter,
  // defaultdict.__new__ in defaultdict_eq). Gated on `higher_stages_idle`.
  if (allow_defs1) {
    std::vector<std::pair<int, CreationSet *>> cands1;
    for (auto &od : owner_depth)
      if (cs_live_defs(od.first) == 1) cands1.push_back({od.second, od.first});
    std::sort(cands1.begin(), cands1.end(), [](const std::pair<int, CreationSet *> &x, const std::pair<int, CreationSet *> &y) {
      return x.first != y.first ? x.first < y.first : x.second->id < y.second->id;
    });
    for (auto &c : cands1) {
      CreationSet *O = c.second;
      AVar *d0 = nullptr;
      for (AVar *d : O->defs)
        if (d && d->cs_map && d->cs_map->get(O->sym) == O) { d0 = d; break; }
      if (!d0 || !d0->contour_is_entry_set || d0->contour == GLOBAL_CONTOUR) continue;
      int hops = 0;
      EntrySet *target = es_climb_to_choice((EntrySet *)d0->contour, &hops);
      if (!target) continue;
      CSFlowGraph *og = new CSFlowGraph;
      og->cs = O;
      for (int k = 0; k < keys.n; k++) {
        auto pit = owner_paths[(size_t)k].find(O);
        if (pit != owner_paths[(size_t)k].end() && pit->second) {
          og->keys.add(keys.v[k]);
          og->paths.add(pit->second);
        }
      }
      if (og->keys.n >= 2 && split_es_by_call_site(target, content.v[0], dbg, og)) return 1;
      // ifa/231: the types alone may give every call one signature, as for
      // the defs>=2 owner above: two instances holding `(int, str)` and
      // `(str, int)` in two list members each reach both types. Key on
      // (type, member slot).
      auto sit = slot_paths.find(O);
      if (sit == slot_paths.end() || sit->second.size() < 2) continue;
      std::vector<std::pair<int, SlotChain *>> skeys;
      for (auto &kv : sit->second) skeys.push_back(kv.first);
      std::sort(skeys.begin(), skeys.end(), [](const std::pair<int, SlotChain *> &x, const std::pair<int, SlotChain *> &y) {
        return x.first != y.first ? x.first < y.first : x.second->id < y.second->id;
      });
      CSFlowGraph *sg = new CSFlowGraph;
      sg->cs = O;
      for (auto &sk : skeys) {
        sg->keys.add(keys.v[sk.first]);
        sg->paths.add(sit->second[sk]);
      }
      if (split_es_by_call_site(target, content.v[0], dbg, sg, true)) return 1;
    }
  }
  if (dbg && cands.empty())
    fprintf(stderr, "[csowner] p=%d cs=%d sym=%s keys=%d NO OWNER reached\n", analysis_pass, I->id,
            I->sym->name ? I->sym->name : "?", keys.n);
  return 0;
}
// Demanded CreationSets whose owners the innermost slot did not separate,
// for the chain key. Asked by route 4 at the end, and only on a pass where
// nothing in it split: the walk is a second one, and any split makes its
// answer stale. The analysis ends only on such a pass, so none is lost.
static Vec<CreationSet *> owner_chain_deferred;
static int split_owner_of_demanded(CreationSet *I, bool dbg, bool allow_defs1 = false) {
  bool deep = false;
  if (split_owner_of_demanded(I, dbg, allow_defs1, false, &deep)) return 1;
  // Two dict fields swapped, `{float}` in `fa` and `{list}` in `fb` against
  // the reverse: both cross `_vals` first, and only the field above it
  // tells the instances apart.
  if (allow_defs1 && deep && !owner_chain_deferred.in(I)) owner_chain_deferred.add(I);
  return 0;
}

// pyc issues/225: partition by class the own `self` of the contour that
// creates the demanded `cs`, when related classes share it (a hoisted union).
static bool partition_own_self(CreationSet *cs, EntrySet *ces, bool dbg) {
  // The receiver only: the method's own `self` (Sym::self), the
  // instance the contour works for, decides whose container this is.
  // Not a positional guess: ast's synthesized `__new__` has no self,
  // and its first formal is the node's first FIELD (BoolOp's `op`,
  // {And, Or}); partitioning that formal once per node class took
  // ast_bridge's FA from 36 s to over 1400 s. Other formals holding
  // related classes are values stored, not the owner.
  Sym *self_sym = ces->fun->sym ? ces->fun->sym->self : nullptr;
  if (!self_sym) return false;
  for (MPosition *p : ces->fun->positional_arg_positions) {
    Var *fv = ces->fun->args.get(p);
    if (!fv || fv->sym != self_sym) continue;
    AVar *f = ces->args.get(p);
    if (!f || !f->out || !union_shares_user_ancestor(f->out)) return false;
    if (class_partition_at(ces->fun, p)) return false;
    record_class_partition(f);
    if (dbg)
      fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s created in es=%d %s: partition formal av=%d by class\n",
              analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", ces->id,
              ces->fun->sym->name ? ces->fun->sym->name : "?", f->id);
    return true;
  }
  return false;
}

// ifa/222: a union kept alive by a shared contour that returns its receiver.
// `dict.__setitem__` does `self._vals = self._vals.append(value)` and
// `list.append` returns its receiver. Once two dicts' `__setitem__` calls
// are bound to one `append` contour E, E's receiver formal holds both
// lists, E returns both, each dict writes both back into its own `_vals`,
// and at the fixed point every in-edge of E carries the same receiver
// union. No type distinguishes the edges, so TYPE_CONFL never splits E, and
// the list (one creation point) has nothing for route 4 to partition.
//
// The distinction is in the types WITHOUT the cycle: which CreationSets of
// the demanded list's class reach each edge's argument along value flow that
// does not pass through E itself. That is the least fixed point with E's
// self-support removed -- what the types ARE, not where a value came from --
// and it is asked only on a demand: `I` (one creation point, irrepresentable
// content) sits in a formal of E together with another CreationSet of its
// class. The demand decides WHETHER; the per-edge key decides WHICH.
static int self_supported_split_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_SELFSUPPORT"); e = v ? atoi(v) : 1; }
  return e;
}
// The CreationSets of `sym` whose creation points reach `from` backward
// without entering contour `E`.
static void reach_defs_avoiding(AVar *from, Sym *sym, EntrySet *E, std::set<CreationSet *> &out) {
  std::vector<AVar *> work;
  std::set<AVar *> seen;
  work.push_back(from);
  seen.insert(from);
  for (size_t h = 0; h < work.size() && h < 200000; h++) {
    AVar *a = work[h];
    if (a->cs_map) {
      CreationSet *c = a->cs_map->get(sym);
      if (c && c->defs.set_in(a)) out.insert(c);
    }
    for (AVar *b : a->backward) {
      if (!b || !b->out || !b->out->type) continue;
      if (b->contour_is_entry_set && b->contour == (void *)E) continue;
      bool holds = false;
      for (CreationSet *c : b->out->type->sorted)
        if (c && c->sym == sym) { holds = true; break; }
      if (holds && seen.insert(b).second) work.push_back(b);
    }
  }
}
[[nodiscard]] static int split_self_supported_receiver(CreationSet *I, bool dbg) {
  if (!I || !I->sym || !self_supported_split_enabled()) return 0;
  // The edges move only when the next pass re-analyzes, so within a pass E
  // still shows every in-edge; split each contour at most once per pass.
  static std::set<EntrySet *> done;
  static int done_pass = -1;
  if (done_pass != analysis_pass) { done.clear(); done_pass = analysis_pass; }
  for (EntrySet *E : fa->ess) {
    if (!E || !E->fun || E->split || done.count(E)) continue;
    Vec<AEdge *> edges;
    for (AEdge *ee : E->edges) if (ee && ee->args.n) edges.add(ee);
    if (edges.n < 2) continue;
    for (MPosition *mp : E->fun->positional_arg_positions) {
      AVar *f = E->args.get(mp);
      if (!f || !f->out || !f->out->type || !f->out->type->set_in(I)) continue;
      int same = 0;
      for (CreationSet *c : f->out->type->sorted)
        if (c && c->sym == I->sym) same++;
      if (same < 2) continue;
      qsort_by_id(edges);
      std::vector<std::set<CreationSet *>> keys;
      Vec<Vec<AEdge *> *> groups;
      for (AEdge *e : edges) {
        std::set<CreationSet *> k;
        AVar *a = e->args.get(mp);
        if (a) reach_defs_avoiding(a, I->sym, E, k);
        int gi = -1;
        for (int i = 0; i < (int)keys.size(); i++) if (keys[(size_t)i] == k) { gi = i; break; }
        if (gi < 0) { keys.push_back(k); groups.add(new Vec<AEdge *>); gi = groups.n - 1; }
        groups.v[gi]->add(e);
        static int verbose = getenv("IFA_DBG_SELFSUPPORT") ? atoi(getenv("IFA_DBG_SELFSUPPORT")) : 0;
        if (dbg && verbose >= 2) {
          fprintf(stderr, "[selfsupport] p=%d cs=%d es=%d fun=%s edge from es%d key:", analysis_pass, I->id, E->id,
                  E->fun->sym && E->fun->sym->name ? E->fun->sym->name : "?", e->from ? e->from->id : -1);
          for (CreationSet *c : k) fprintf(stderr, " %d", c->id);
          fprintf(stderr, "\n");
        }
      }
      if (groups.n < 2) continue;
      ESSplitDecision *dec = new ESSplitDecision;
      dec->av = f;
      dec->es = E;
      dec->avpos = nullptr;
      dec->fsetters = SPLIT_TYPE;
      dec->fmark = SPLIT_VALUE;
      dec->type_only = false;
      dec->all_edges.copy(edges);
      for (int i = 1; i < groups.n; i++) dec->groups.add(groups.v[i]);
      if (dbg)
        fprintf(stderr, "[selfsupport] p=%d cs=%d es=%d SPLIT edges=%d -> %d group(s)\n", analysis_pass, I->id, E->id,
                edges.n, groups.n);
      log(LOG_SPLITTING, "SPLIT ES SELF-SUPPORTED es %d edges %d groups %d (for demanded cs %d)\n", E->id, edges.n,
          groups.n, I->id);
      cur_split_subkind = "ES_SELF_SUPPORTED";
      cur_split_demand_cs = I;
      int r = apply_entry_set_split(dec);
      cur_split_subkind = nullptr;
      cur_split_demand_cs = nullptr;
      done.insert(E);
      if (r) return 1;
    }
  }
  return 0;
}

// A front end may demand that the objects of a type written after their
// construction be kept apart from those that are not
// (ifa_demand_store_separation), so a language can let the unwritten ones be
// shared. A demand, not structure: nothing splits unless a front end named
// the type and the program writes some of its objects and not others.
//
// For each CreationSet of a demanded sym with two or more creation points,
// walk `backward` from the object of every store into it (a setter whose
// object is not a fresh `new`, which is how a constructor fills its
// fields): the creation points the walk reaches may be written; the others
// move to one new CreationSet. The walk is call-context matched, so a
// helper that passes both kinds through keeps them apart.
static const int kStoreWalkStates = 200000;
[[nodiscard]] static int split_css_by_stores() {
  if (!store_demanded_syms.n) return 0;
  const bool dbg = getenv("IFA_DBG_STORESPLIT") != nullptr;
  auto fresh = [](Var *v) { return v && v->def && v->def->prim && v->def->prim->index == P_prim_new; };
  // The object operands of the stores, by the CreationSets they may hold.
  Map<CreationSet *, Vec<AVar *> *> stores;
  for (EntrySet *es : fa->ess) {
    if (!es || !es->fun) continue;
    for (PNode *pn : es->fun->fa_all_PNodes) {
      if (!pn || !pn->prim || pn->rvals.n < 2) continue;
      if (pn->prim->index != P_prim_setter && pn->prim->index != P_prim_set_index_object) continue;
      if (fresh(pn->rvals[1])) continue;
      AVar *obj = make_AVar(pn->rvals[1], es);
      if (!obj || !obj->out) continue;
      for (CreationSet *c : obj->out->sorted) {
        if (!c || !c->sym || !store_demanded_syms.set_in(c->sym)) continue;
        Vec<AVar *> *v = stores.get(c);
        if (!v) stores.put(c, (v = new Vec<AVar *>));
        v->set_add(obj);
      }
    }
  }
  int acted = 0;
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->sym || !store_demanded_syms.set_in(cs->sym)) continue;
    Vec<AVar *> *objs = stores.get(cs);
    if (!objs) continue;  // nothing writes it: no demand
    Vec<AVar *> defs;
    for (AVar *d : cs->defs) if (d) defs.add(d);
    if (defs.n < 2) continue;
    // Call-context matched (callctx_step, as route 4's walk): a walk that
    // entered a helper through one call's result leaves it only through
    // that call, so a helper both kinds pass through doesn't merge them.
    // Past the bound every creation point counts as written.
    std::set<std::pair<AVar *, CallCtx *>> seen;
    std::vector<std::pair<AVar *, CallCtx *>> work;
    for (AVar *o : *objs)
      if (o && seen.insert({o, nullptr}).second) work.push_back({o, nullptr});
    bool overflow = false;
    Vec<AVar *> reached;
    for (size_t h = 0; h < work.size(); h++) {
      if (work.size() > (size_t)kStoreWalkStates) { overflow = true; break; }
      AVar *y = work[h].first;
      CallCtx *c = work[h].second;
      reached.set_add(y);
      for (AVar *x : y->backward) {
        if (!x) continue;
        bool ok;
        CallCtx *nc = callctx_step(y, x, c, ok, kCallMatchNumeric);
        if (ok && seen.insert({x, nc}).second) work.push_back({x, nc});
      }
    }
    Vec<AVar *> unwritten;
    if (!overflow)
      for (AVar *d : defs) if (!reached.set_in(d)) unwritten.add(d);
    if (dbg)
      fprintf(stderr, "[storesplit] p=%d cs=%d sym=%s defs=%d stores=%d walked=%zu%s unwritten=%d\n", analysis_pass,
              cs->id, cs->sym->name ? cs->sym->name : "?", defs.n, objs->set_count(), work.size(),
              overflow ? " (bound)" : "", unwritten.n);
    if (!unwritten.n || unwritten.n == defs.n) continue;
    CreationSet *ncs = new CreationSet(cs);
    ncs->split = cs;
    for (AVar *d : unwritten) d->cs_map->put(cs->sym, ncs);
    Vec<AVar *> keep;
    cs->defs.set_difference(unwritten, keep);
    cs->defs.move(keep);
    if (dbg)
      fprintf(stderr, "[storesplit] p=%d cs=%d sym=%s -> cs=%d takes %d unwritten creation point(s)\n", analysis_pass,
              cs->id, cs->sym->name ? cs->sym->name : "?", ncs->id, unwritten.n);
    acted = 1;
  }
  return acted;
}

// A front end may demand that the objects of a type made at different
// creation points (Vars: allocation sites) be kept apart
// (ifa_demand_site_separation), when a language names an object by where it
// is made (langwb Own's cells: "the cell made at 22:14"). A CreationSet of a
// demanded sym whose creation points are at two or more sites splits into
// one per site; contours of one site stay together.
[[nodiscard]] static int split_css_by_sites() {
  if (!site_demanded_syms.n) return 0;
  int acted = 0;
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->sym || !site_demanded_syms.set_in(cs->sym)) continue;
    Vec<Var *> sites;
    for (AVar *d : cs->defs) if (d && d->var) sites.set_add(d->var);
    sites.set_to_vec();
    if (sites.n < 2) continue;
    qsort_by_id(sites);
    for (int i = 1; i < sites.n; i++) {
      Vec<AVar *> moved;
      for (AVar *d : cs->defs) if (d && d->var == sites.v[i]) moved.add(d);
      if (!moved.n) continue;
      CreationSet *ncs = new CreationSet(cs);
      ncs->split = cs;
      for (AVar *d : moved) d->cs_map->put(cs->sym, ncs);
      Vec<AVar *> keep;
      cs->defs.set_difference(moved, keep);
      cs->defs.move(keep);
      acted = 1;
    }
  }
  return acted;
}

// The objects of a root-demanded type that
// different roots (a language's tasks, named by their functions) reach must
// be in different CreationSets, so a race check can tell one task's object
// from another's. The key is the set of roots a contour is reached from (a
// bitmask over demand_roots, through incoming call edges): callers with the
// same roots stay together. Two actuators, as route 4 has:
//  - creation points in contours with different root sets get a
//    CreationSet per root set (like JOINSPLIT);
//  - a creation point in a contour reached from two or more roots: climb
//    to the nearest contour whose callers differ in roots, and split it by
//    them (an ES split keyed by roots, not types).
[[nodiscard]] static int split_css_by_roots() {
  if (!root_demanded_syms.n || demand_roots.n < 2) return 0;
  const bool dbg = getenv("IFA_DBG_ROOTSPLIT") != nullptr;
  // Root masks, to a fixed point over live incoming edges.
  Map<EntrySet *, uint64_t> mask;
  auto m_of = [&](EntrySet *es) -> uint64_t { return es ? mask.get(es) : 0; };
  for (EntrySet *es : fa->ess) {
    if (!es || !es->fun || !es->fun->sym) continue;
    for (int i = 0; i < demand_roots.n && i < 64; i++)
      if (demand_roots.v[i] == es->fun->sym) mask.put(es, uint64_t{1} << i);
  }
  for (bool grew = true; grew;) {
    grew = false;
    for (EntrySet *es : fa->ess) {
      if (!es) continue;
      uint64_t m = m_of(es);
      for (AEdge *e : es->edges) if (edge_is_live(e)) m |= m_of(e->from);
      if (m != m_of(es)) { mask.put(es, m); grew = true; }
    }
  }
  auto bits = [](uint64_t m) { return __builtin_popcountll(m); };
  int acted = 0;
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->sym || !root_demanded_syms.set_in(cs->sym)) continue;
    Vec<AVar *> defs;
    for (AVar *d : cs->defs) if (d && d->contour_is_entry_set) defs.add(d);
    if (!defs.n) continue;
    uint64_t all = 0;
    for (AVar *d : defs) all |= m_of((EntrySet *)d->contour);
    if (bits(all) < 2) continue;  // one root (or none) reaches it: no demand
    // 1) Creation points whose contours have different root sets.
    Vec<uint64_t> keys;
    for (AVar *d : defs) keys.set_add(m_of((EntrySet *)d->contour));
    keys.set_to_vec();
    if (keys.n >= 2) {
      uint64_t k0 = m_of((EntrySet *)defs.v[0]->contour);
      for (uint64_t k : keys) {
        if (k == k0) continue;
        Vec<AVar *> moved;
        for (AVar *d : defs) if (m_of((EntrySet *)d->contour) == k) moved.add(d);
        CreationSet *ncs = new CreationSet(cs);
        ncs->split = cs;
        for (AVar *d : moved) d->cs_map->put(cs->sym, ncs);
        Vec<AVar *> keep;
        cs->defs.set_difference(moved, keep);
        cs->defs.move(keep);
        if (dbg)
          fprintf(stderr, "[rootsplit] p=%d cs=%d sym=%s roots=%llx -> cs=%d (%d creation point(s))\n", analysis_pass,
                  cs->id, cs->sym->name ? cs->sym->name : "?", (unsigned long long)k, ncs->id, moved.n);
        acted = 1;
      }
      continue;
    }
    // 2) One root set with two or more roots: climb (breadth first, over
    // every live caller) to the nearest contour whose callers differ in
    // roots, and split it by them. A creation point reached through two
    // helpers with the same roots (`fresh` called from `work` and from
    // `deeper`) climbs past both.
    Vec<EntrySet *> climb, seen;
    climb.add((EntrySet *)defs.v[0]->contour);
    seen.set_add(climb.v[0]);
    for (int at = 0; at < climb.n && at < 256; at++) {
      EntrySet *es = climb.v[at];
      Vec<AEdge *> in;
      for (AEdge *e : es->edges) if (e && e->args.n && edge_is_live(e)) in.add(e);
      Vec<uint64_t> ks;
      for (AEdge *e : in) ks.set_add(m_of(e->from));
      ks.set_to_vec();
      if (ks.n >= 2) {
        if (es->split) break;
        qsort_by_id(in);
        ESSplitDecision *dec = new ESSplitDecision;
        dec->av = defs.v[0];
        dec->es = es;
        dec->avpos = nullptr;
        dec->fsetters = SPLIT_TYPE;
        dec->fmark = SPLIT_VALUE;
        dec->type_only = false;  // the groups differ by root, not by type
        dec->all_edges.copy(in);
        uint64_t k0 = m_of(in.v[0]->from);
        for (uint64_t k : ks) {
          if (k == k0) continue;
          Vec<AEdge *> *g = new Vec<AEdge *>;
          for (AEdge *e : in) if (m_of(e->from) == k) g->add(e);
          dec->groups.add(g);
        }
        if (dbg)
          fprintf(stderr, "[rootsplit] p=%d cs=%d sym=%s splits es=%d fun=%s (%d caller root set(s))\n", analysis_pass,
                  cs->id, cs->sym->name ? cs->sym->name : "?", es->id,
                  es->fun && es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?", ks.n);
        cur_split_subkind = "ES_BY_ROOT";
        if (apply_entry_set_split(dec)) acted = 1;
        cur_split_subkind = nullptr;
        break;
      }
      for (AEdge *e : in)
        if (e->from && seen.set_add(e->from)) climb.add(e->from);
    }
  }
  return acted;
}

// pyc issues/226: the CreationSet a creation point copies, when the copy has
// its source's type: a `P_prim_copy` whose operand holds exactly one
// CreationSet of `cs`'s sym, with every value the copying contour stores in a
// field already in that field of the source. A partition that would give such
// a copy a new CreationSet hands it back to the source's instead. A new one
// comes back as a new receiver wherever the copy flows into what is copied
// (`t = copy.deepcopy(t)`), needs a `__deepcopy__` contour of its own, and
// makes the next copy, without end.
//
// The field test is what makes it a type rule. A `BinOp` whose children were
// copied to other CreationSets is not its source's type, and handing it back
// merged two trees the program keeps apart. Leaves go back first; a parent
// follows on a later pass, once its children's CreationSets are the source's.
//
// A copy written with another type outside the copying contour is separated
// by the demand on the source's CreationSet: that is then the one being
// partitioned, which this never returns.
//
// `*unsettled` is set when only untagged values disagree: a `__deepcopy__`
// contour made on this pass still reads the contour every scalar's copy
// shares, and stage 1 has yet to separate it. The caller waits while a higher
// stage is acting; answering on those types made a new CreationSet, hence a
// new contour, whose scalars were unsettled in turn.
//
// The source may be several CreationSets, and a child's CreationSet may
// differ from the source's while its type does not. Two classes that hold
// each other (`U(x)`, `B(left, right)`) copied into themselves gave a new `U`
// and a new `B` in turn, each holding all the earlier ones and itself: no
// child ever went back first. So children compare by structure (cs_simulates).
struct CSPairs {
  std::set<std::pair<CreationSet *, CreationSet *>> held;    // assumed, or shown
  std::set<std::pair<CreationSet *, CreationSet *>> failed;  // no under some assumptions is no
  std::vector<std::pair<CreationSet *, CreationSet *>> trail;
  int steps = 0;
};
static bool cs_simulates(CreationSet *q, CreationSet *c, CSPairs &assumed);

// Is every value of `t` one that `of` holds already, by structure?
static bool type_simulates(AType *of, AType *t, CSPairs &assumed) {
  if (!t) return true;
  for (CreationSet *c : t->type->sorted) {
    if (!c || !c->sym) continue;
    if (!of) return false;
    if (of->type->set_in(c)) continue;
    bool found = false;
    for (CreationSet *q : of->type->sorted)
      if (q && q->sym == c->sym) {
        const size_t mark = assumed.trail.size();
        if (cs_simulates(q, c, assumed)) { found = true; break; }
        for (; assumed.trail.size() > mark; assumed.trail.pop_back()) assumed.held.erase(assumed.trail.back());
      }
    if (!found) return false;
  }
  return true;
}

// Does `q` hold in each field everything `c` holds there? Coinductive: a pair
// met again while it is being compared is assumed, so two recursive
// structures of the same shape are equal. Bounded; past the bound, no.
static bool cs_simulates(CreationSet *q, CreationSet *c, CSPairs &assumed) {
  if (q == c) return true;
  if (!q || !c || q->sym != c->sym) return false;
  if (c->sym->type_kind != Type_RECORD) return !c->sym->element && !c->vars.n;
  if (!c->defs.n || !q->defs.n) return false;
  if (assumed.held.count({q, c})) return true;
  if (assumed.failed.count({q, c}) || ++assumed.steps > 4096) return false;
  assumed.held.insert({q, c});
  assumed.trail.push_back({q, c});
  for (AVar *iv : c->vars) {
    if (!iv || !iv->out || !iv->out->type->sorted.n) continue;
    AVar *of = iv->var->avars.get(q);
    if (!type_simulates(of ? of->out : nullptr, iv->out, assumed)) {
      assumed.failed.insert({q, c});
      return false;
    }
  }
  return true;
}

// Does the copy `d` store in the fields of `cs` only what `one` holds?
static bool copy_stores_simulated(AVar *d, CreationSet *cs, CreationSet *one) {
  CSPairs assumed;
  for (AVar *iv : cs->vars) {
    if (!iv) continue;
    AVar *of = iv->var->avars.get(one);
    for (AVar *w : iv->backward) {
      if (!w || !w->contour_is_entry_set || w->contour != d->contour || !w->out) continue;
      if (!type_simulates(of ? of->out : nullptr, w->out, assumed)) return false;
    }
  }
  return true;
}

static bool older_equal(CreationSet *a, CreationSet *b) {
  CSPairs ab, ba;
  return a->id < b->id && cs_simulates(a, b, ab) && cs_simulates(b, a, ba);
}

static CreationSet *copy_source_cs(AVar *d, CreationSet *cs, bool *unsettled) {
  PNode *p = d && d->var ? d->var->def : nullptr;
  if (!p || !p->prim || p->prim->index != P_prim_copy || !d->contour_is_entry_set || !p->rvals.n) return nullptr;
  AVar *src = make_AVar(p->rvals[p->rvals.n - 1], (EntrySet *)d->contour);
  CreationSet *one = nullptr;
  bool several = false;
  for (CreationSet *c : src->out->sorted) {
    if (!c || c->sym != cs->sym) continue;
    if (one) several = true;
    else one = c;
  }
  if (several) {
    // Of several equal ones, the oldest: two that hold the same would
    // otherwise pass the copy back and forth. A parent that is older and
    // equal keeps it (the caller moves nothing).
    CreationSet *home = nullptr;
    for (CreationSet *c : src->out->sorted)
      if (c && c->sym == cs->sym && c != cs && (!home || c->id < home->id) && copy_stores_simulated(d, cs, c)) home = c;
    return home && older_equal(cs, home) ? cs : home;
  }
  if (!one || one == cs) return nullptr;
  bool scalar_differs = false;
  for (AVar *iv : cs->vars) {
    if (!iv) continue;
    AVar *of = iv->var->avars.get(one);
    for (AVar *w : iv->backward) {
      if (!w || !w->contour_is_entry_set || w->contour != d->contour || !w->out) continue;
      // `->type`: a copied constant is a value of the constant's type.
      for (CreationSet *c : w->out->type->sorted) {
        if (!c || !c->sym) continue;
        if (of && of->out && of->out->type->set_in(c)) continue;
        if (c->sym->type_kind == Type_RECORD || c->sym->element) return nullptr;
        // An untagged value's type is its sym, whichever CreationSet it is.
        bool same = false;
        if (of && of->out)
          for (CreationSet *q : of->out->type->sorted) if (q && q->sym == c->sym) { same = true; break; }
        if (!same) scalar_differs = true;
      }
    }
  }
  if (scalar_differs) {
    *unsettled = true;
    return nullptr;
  }
  return older_equal(cs, one) ? cs : one;
}

// A front end's demand (ifa_demand_content_separation): does an object of
// `cs` reach one of a demanded type through what it holds? Then a type
// confluence on its content is a demand: the front end tells programs apart
// by what such an object holds (langwb Own's rule 13: a value that must be
// finished, in one `Some` and not in another).
static bool holds_content_demanded(CreationSet *cs) {
  if (!content_demanded_syms.n || !cs) return false;
  Vec<CreationSet *> seen, work;
  seen.set_add(cs);
  work.add(cs);
  for (int i = 0; i < work.n; i++) {
    Vec<AVar *> content;
    cs_content_avars_both(work.v[i], content);
    for (AVar *c : content) {
      if (!c->out) continue;
      for (CreationSet *h : c->out->sorted) {
        if (!h || !h->sym) continue;
        if (content_demanded_syms.set_in(h->sym)) return true;
        if (seen.set_add(h)) work.add(h);
      }
    }
  }
  return false;
}

[[nodiscard]] static int split_css_by_defs(int higher_stages_idle) {
  if (!csdefsplit_enabled()) return 0;
  const bool dbg = getenv("IFA_DBG_CSDEFSPLIT") != nullptr;
  // Entry trace. Absence of the per-CS lines below has THREE causes --
  // the stage was never reached (gated out by !analyze_again), it was
  // reached with an empty candidate list, or every candidate was filtered
  // as dead -- and they are not the same finding. Print on entry so the
  // three can be told apart.
  int analyze_again = 0;
  // ifa/133: bring the VIOLATION demand here directly, instead of via stage
  // 5. On `bh` stage 5 is starved on all 40 passes (`analyze_again=1 ->
  // starved`), so a violation is never consulted -- and un-starving it by
  // lifting the cascade gate costs 16 suite tests, which is the retreat
  // CLAUDE.md warns about. But the deferral does not need the STAGE: route 4
  // runs on EVERY pass regardless, and all the demand has to do is name a
  // CreationSet. So walk each violation backward and offer every CreationSet
  // on the path -- the one that MERGED is generally upstream of the one where
  // the union is observed.
  // issues/128 step 3: a MIXED field write is a demand. Asked on the
  // CONVERGED types, from this pass's writes: a receiver whose record
  // classes split into those with their OWN evidence for the field (a write
  // through a receiver of that one class) and those without, which hold the
  // field only because this union write promoted it onto them. (The probe
  // cannot see this at convergence: the promotion itself makes every member
  // "have" the field.) The union is formed upstream of the write, so walk
  // the receiver's value flow backward and name every CreationSet on it,
  // exactly as a violation does. The rungs below then
  // partition the one that merged, or decline when the union is genuine.
  Vec<CreationSet *> field_named;
  // Only when no higher stage acted this pass (`higher_stages_idle`). Not because
  // the types are unconverged (ifa/157: they are converged when this runs)
  // but because a union that a higher stage is still separating is not yet
  // the program's: plcfrs's pass-0 'count' write spans seven classes, and
  // acting on it named 93-184 CreationSets and added 306 to the analysis
  // for no verdict change.
  if (higher_stages_idle) {
    static int dbg_fm = getenv("IFA_DBG_FIELDMIXED") ? 1 : 0;
    std::set<std::pair<int, std::string>> native;
    auto record_classes = [](AVar *obj, Vec<Sym *> &out) {
      if (!obj->out) return;
      for (CreationSet *c : obj->out->sorted)
        if (c && c->sym && c->sym->type_kind == Type_RECORD && c->sym != sym_closure) out.set_add(c->sym);
      out.set_to_vec();
    };
    for (auto &w : field_writes) {
      Vec<Sym *> cls;
      record_classes(w.first, cls);
      if (cls.n == 1) native.insert({cls.v[0]->id, w.second});
    }
    // Once per (receiver, field) for the whole analysis, so a test can pin
    // the lines without depending on the pass count.
    static std::set<std::pair<AVar *, std::string>> reported;
    // Recording order is flow order, which any change to the walk moves;
    // the [fieldmixed] lines a test pins must not. Report by receiver id.
    std::vector<std::pair<AVar *, cchar *>> fw_sorted(field_writes);
    std::sort(fw_sorted.begin(), fw_sorted.end(), [](const auto &x, const auto &y) {
      if (x.first->id != y.first->id) return x.first->id < y.first->id;
      return strcmp(x.second, y.second) < 0;
    });
    for (auto &w : fw_sorted) {
      Vec<Sym *> cls;
      record_classes(w.first, cls);
      if (cls.n < 2) continue;
      int have = 0, miss = 0;
      for (Sym *c : cls) (native.count({c->id, w.second}) ? have : miss)++;
      if (!have || !miss) continue;
      // Name only the CONFLUENCE: a CreationSet whose content (the AVar on
      // the walk) still carries both sides, a class with its own writer and
      // one without. Naming every CreationSet on the walk was a fan: one
      // transient pass-0 union on plcfrs named 184, and the cascade added
      // 306 CreationSets with no verdict change.
      Vec<AVar *> seen, work;
      seen.set_add(w.first);
      work.add(w.first);
      int named = 0;
      for (int i = 0; i < work.n && i < 20000; i++)
        for (AVar *b : work.v[i]->backward)
          if (b && seen.set_add(b)) {
            work.add(b);
            if (b->contour_is_entry_set || b->contour == GLOBAL_CONTOUR || !b->out) continue;
            CreationSet *bcs = (CreationSet *)b->contour;
            if (!bcs || !fa->css_set.set_in(bcs)) continue;
            int bh = 0, bm = 0;
            for (CreationSet *c : b->out->sorted)
              if (c && c->sym && cls.in(c->sym)) (native.count({c->sym->id, w.second}) ? bh : bm)++;
            if (bh && bm && field_named.set_add(bcs)) ++named;
          }
      if (dbg_fm && reported.insert({w.first, w.second}).second) {
        qsort(cls.v, cls.n, sizeof(cls.v[0]), [](const void *x, const void *y) {
          return strcmp((*(Sym *const *)x)->name ? (*(Sym *const *)x)->name : "",
                        (*(Sym *const *)y)->name ? (*(Sym *const *)y)->name : "");
        });
        fprintf(stderr, "[fieldmixed] '%s' on", w.second);
        for (Sym *c : cls)
          fprintf(stderr, " %s%s", c->name ? c->name : "?", native.count({c->id, w.second}) ? "" : "(no own writer)");
        fprintf(stderr, " -> names %d CreationSet(s)\n", named);
      }
    }
  }
  // ifa/102 / ifa/132: an UNTAGGED DISPATCH AMBIGUITY is a demand. A send
  // whose receiver holds two CreationSets of one sym that carries no runtime
  // class tag (a builtin container: `list`, `tuple`, `dict`, ... -- only
  // Type_RECORD instances carry `__pyc_tag`), dispatched to two contours of
  // the same function that return DIFFERENT types, cannot be resolved by
  // codegen: both receivers have one C representation and nothing at run
  // time says which contour applies. That used to reach codegen as
  // `matching function not found` -- a demand FA never observed (quameon:
  // `self.charges[j]` over an int-list and a float-list, two
  // list.__getitem__ contours returning int64 and float64).
  //
  // The two receivers met upstream, so walk the receiver's value flow back
  // to the CONFLUENCE -- a CreationSet whose content holds both -- and name
  // it, exactly as the field demand above does; the rungs below then
  // partition it by creation point or decline. Same cascade gate, for
  // the same reason.
  Vec<CreationSet *> dispatch_named;
  // When the ambiguous receivers meet not in a CreationSet but in the
  // CALLING CONTOUR's own formal -- one method contour receiving two
  // CreationSets of one (tagged) class, so that `self.member` reads both
  // members' contents -- the confluence is that formal, and the demanded
  // separation is per receiver CreationSet (split_edges, PER_CS_RECEIVER's
  // primitive). quameon: es=701 compute_en_value got self = {coulomb_pot
  // #1960, #3451}, whose `charges` are an int-list and a float-list.
  Vec<AVar *> per_cs_formals;
  // pyc issues/226: a formal of several classes named with the feeders
  // that get their own parts (split_edges_named); absent for one class.
  Map<AVar *, Vec<CreationSet *> *> per_cs_named;
  static int dbg_ut = getenv("IFA_DBG_UNTAGGED") ? atoi(getenv("IFA_DBG_UNTAGGED")) : 0;
  if (higher_stages_idle) {
    static std::set<std::pair<int, int>> reported_ut;  // (es id, pnode id), once per analysis
    // The backtrack of an untagged ambiguity at `pn`: the operand values
    // `brecvs` hold the CreationSets `untagged_amb`, which nothing at run time
    // tells apart. Names the confluence: a CreationSet whose content holds two
    // of them, or else the formal of one class that several of their
    // supplying CreationSets meet in. Shared by the dispatch demand below and
    // the isinstance demand (pyc issues/224).
    auto backtrack_untagged = [&](EntrySet *es, PNode *pn, Vec<AVar *> &brecvs,
                                  Vec<CreationSet *> &untagged_amb, Vec<AEdge *> *edges) {
      auto n_amb = [&](AVar *av) {
        int k = 0;
        if (av && av->out)
          for (CreationSet *c : av->out->sorted) if (c && untagged_amb.set_in(c)) ++k;
        return k;
      };
      // A CreationSet whose content holds two of them is the
      // confluence, as for the one-sym case below.
      int named = 0;
      for (CreationSet *ocs : fa->css) {
        if (!ocs || !ocs->sym || ocs->sym == sym_closure) continue;
        bool hit = false;
        for (AVar *mv : ocs->vars) if (n_amb(mv) >= 2) { hit = true; break; }
        if (!hit && ocs->added_element_var && ocs->sym->element && ocs->sym->element->var)
          hit = n_amb(unique_AVar(ocs->sym->element->var, ocs)) >= 2;
        // A CreationSet with one creation point cannot be partitioned, so
        // naming it settles nothing: its site has to occur once per
        // receiver, which is the formal walk below. (A synthesized
        // `__deepcopy__`'s copy, made once in a contour every Constant
        // reaches, was named here every pass and never split.)
        int ndefs = 0;
        for (AVar *d : ocs->defs) if (d) ++ndefs;
        if (hit && ndefs >= 2 && dispatch_named.set_add(ocs)) ++named;
      }
      // Otherwise they meet in a function contour, read from the
      // members of several receiver CreationSets of one class: the
      // confluence is the formal holding those receivers. Walk the
      // receiver back to the members that supply it, through calls into
      // this contour (`repr(self.args)` meets in `repr`, but the
      // receivers are its caller's `self`), and name the formal of the
      // NEAREST contour on the walk two or more of whose CreationSets
      // are those members' contours.
      //
      // Only a contour reached WITHOUT crossing a CreationSet's content is a
      // candidate. Past a member or element, the values met in that
      // CreationSet, so it is the confluence (named above when it can be
      // partitioned, route 4's otherwise); a contour upstream of it, such as
      // the `append` that filled a list, stores every part into the same
      // CreationSet whatever it is split into, and the demand stays (pyc
      // issues/226: the deepcopy-and-walk programs split `append`,
      // `__setitem__` and `__pyc_bind__` per Constant every pass and never
      // converged). The walk still goes on past it to collect feeders.
      Vec<CreationSet *> feeders;
      Vec<EntrySet *> walked_es, walked_es_set;
      if (!named) {
        if (walked_es_set.set_add(es)) walked_es.add(es);
        // Two walks over the same links: the first stops at CreationSet
        // content and collects the candidate contours, the second goes on
        // through it and collects the feeders.
        for (int pass2 = 0; pass2 < 2; pass2++) {
          Vec<AVar *> seen, work;
          for (AVar *r : brecvs)
            if (r && seen.set_add(r)) work.add(r);
          for (int i = 0; i < work.n && i < 20000; i++) {
            AVar *a = work.v[i];
            if (!pass2 && a->contour_is_entry_set && a->contour && a->contour != GLOBAL_CONTOUR &&
                walked_es_set.set_add((EntrySet *)a->contour))
              walked_es.add((EntrySet *)a->contour);
            Vec<AVar *> preds;
            for (AVar *b : a->backward) if (b) preds.add(b);
            if (a->lvalue) preds.add(a->lvalue);
            for (AVar *b : preds) {
              if (!n_amb(b)) continue;
              bool b_in_cs = b->contour != GLOBAL_CONTOUR && !b->contour_is_entry_set && b->contour;
              if (!pass2 && b_in_cs) continue;
              if (b_in_cs) feeders.set_add((CreationSet *)b->contour);
              if (seen.set_add(b)) work.add(b);
            }
          }
        }
      }
      for (int wi = 0; !named && wi < walked_es.n; wi++) {
        EntrySet *wes = walked_es.v[wi];
        if (!wes->fun) continue;
        for (MPosition *mp : wes->fun->positional_arg_positions) {
          AVar *fv = wes->args.get(mp);
          if (!fv || !fv->out || !fv->out->type || fv->out->type->sorted.n < 2) continue;
          Sym *cls = nullptr;
          bool one_class = true;
          int fed = 0;
          for (CreationSet *c : fv->out->type->sorted) {
            if (!c || !c->sym || c->sym->type_kind != Type_RECORD) { one_class = false; break; }
            if (!cls) cls = c->sym;
            else if (cls != c->sym) { one_class = false; break; }
            if (feeders.set_in(c)) ++fed;
          }
          if (one_class && fed >= 2 && per_cs_formals.set_add(fv)) ++named;
          if (one_class || per_cs_formals.set_in(fv)) continue;
          // Several classes besides None: `{None, C#1, C#2}` is the one-class
          // shape with a None beside it, not this one (plcfrs' `__eq__(self,
          // other)`, whose `other` split three ways left `x == y` over the
          // union three ChartItem.__eq__ contours to choose between).
          {
            Vec<Sym *> classes;
            for (CreationSet *c : fv->out->type->sorted)
              if (c && c->sym && c->sym != sym_nil_type && c->sym->type != sym_nil_type) classes.set_add(c->sym);
            if (classes.set_count() < 2) continue;
          }
          // pyc issues/226: several classes, and two or more of the
          // feeders are CreationSets of ONE of them: those get their own
          // contours and the rest stay together. One call edge bringing
          // every node class plus the Constants it reads `value` from is
          // the shape; a by-class split cannot separate the Constants and
          // a split of every CreationSet is no longer demand-shaped.
          std::map<Sym *, Vec<CreationSet *>> fed_by_class;
          for (CreationSet *c : fv->out->type->sorted)
            if (c && c->sym && c->sym->type_kind == Type_RECORD && feeders.set_in(c)) fed_by_class[c->sym].add(c);
          Vec<CreationSet *> *pick = nullptr;
          for (auto &kv : fed_by_class)
            if (kv.second.n >= 2 && (!pick || kv.second.n > pick->n)) pick = &kv.second;
          if (!pick || pick->n == fv->out->type->sorted.n) continue;
          if (per_cs_formals.set_add(fv)) {
            Vec<CreationSet *> *v = new Vec<CreationSet *>;
            for (CreationSet *c : *pick) v->set_add(c);
            per_cs_named.put(fv, v);
            ++named;
          }
        }
      }
      if (dbg_ut && reported_ut.insert({es->id, pn->id}).second)
      {
        fprintf(stderr, "[untagged] %s: %d untagged receiver(s) to different functions -> names %d\n",
                (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", untagged_amb.set_count(), named);
        if (dbg_ut > 1) {
          fprintf(stderr, "[untagged]   at %s:%d recv:", pn->code ? pn->code->pathname() : "?", pn->code ? pn->code->line() : 0);
          for (CreationSet *c : untagged_amb) if (c) fprintf(stderr, " cs%d(%s)", c->id, c->sym->name ? c->sym->name : "?");
          fprintf(stderr, " funs:");
          if (edges) for (AEdge *e : *edges) if (e && e->fun) fprintf(stderr, " %s/%d", e->fun->sym->name ? e->fun->sym->name : "?", e->fun->sym->id);
          fprintf(stderr, "\n");
        }
      }
      if (dbg_ut > 1) {
        fprintf(stderr, "[untagged]   feeders:");
        for (CreationSet *c : feeders) if (c) fprintf(stderr, " cs%d(%s)", c->id, c->sym && c->sym->name ? c->sym->name : "?");
        fprintf(stderr, "\n");
      }
    };
    for (EntrySet *es : fa->ess) {
      if (!es) continue;
      for (int mi = 0; mi < es->out_edge_map.n; mi++) {
        PNode *pn = es->out_edge_map.v[mi].key;
        Vec<AEdge *> *edges = es->out_edge_map.v[mi].value;
        if (!pn || !edges || edges->n < 2 || pn->rvals.n < 1) continue;
        // Two edges to DIFFERENT contours of ONE function with different
        // return types.
        bool ambiguous = false;
        for (int i = 0; i < edges->n && !ambiguous; i++)
          for (int j = i + 1; j < edges->n && !ambiguous; j++) {
            AEdge *a = edges->v[i], *b = edges->v[j];
            if (!a || !b || !a->to || !b->to || a->to == b->to || a->fun != b->fun || !a->fun) continue;
            if (!a->fun->rets.n) continue;
            AVar *ra = make_AVar(a->fun->rets[0], a->to), *rb = make_AVar(b->fun->rets[0], b->to);
            AType *ta = ra->out ? ra->out->type : nullptr, *tb = rb->out ? rb->out->type : nullptr;
            if (ta && tb && ta != tb && ta->n && tb->n) ambiguous = true;
          }
        // pyc issues/222: two DIFFERENT functions whose receivers are
        // untagged CreationSets (`str(self.cmd)` over {list, str}). Codegen
        // discriminates tagged receivers by class tag and None by a null
        // test, and takes at most ONE untagged candidate as the final arm
        // (cg.cc's `directs`); a second, not an interchangeable clone of
        // the first, is refused. So this is the same demand, over
        // different syms.
        Vec<CreationSet *> untagged_amb;
        // The receivers: rvals[1] for a direct send; for a bound-method
        // call (`x.m()` is `(x.m)()`, rvals[0] a closure) the closure's
        // bound value.
        Vec<AVar *> brecvs;
        if (pn->rvals.n >= 2) brecvs.add(make_AVar(pn->rvals[1], es));
        {
          AVar *callee = make_AVar(pn->rvals[0], es);
          {
            Vec<AVar *> bound;  // ifa/221: a bound-site marker's receivers too
            bound_receivers(callee, es, bound);
            for (AVar *bv : bound) brecvs.set_add(bv);
          }
        }
        Vec<CreationSet *> recv_css;
        for (AVar *r : brecvs)
          if (r && r->out)
            for (CreationSet *c : r->out->sorted) if (c) recv_css.set_add(c);
        if (!ambiguous) {
          std::map<CreationSet *, std::set<Fun *>> reaches;
          if (recv_css.n)
            for (AEdge *e : *edges) {
              if (!e || !e->fun || !e->to) continue;
              Map<MPosition *, AVar *> &args = e->filtered_args.n ? e->filtered_args : e->args;
              form_MPositionAVar(x, args) {
                // The receiver only (call position 2: after the selector,
                // or the bound value after the closure): an untagged
                // ARGUMENT is not dispatched on.
                if (!x->key || !x->value || !x->value->out || !x->key->is_positional() || x->key->pos.n != 1 ||
                    Position2int(x->key->pos[0]) != 2)
                  continue;
                for (CreationSet *c : x->value->out->sorted)
                  if (c && c->sym && c->sym->type_kind != Type_RECORD && c->sym != sym_closure &&
                      c->sym != sym_nil_type && recv_css.set_in(c))
                    reaches[c].insert(e->fun);
              }
            }
          if (dbg_ut > 2) {
            fprintf(stderr, "[untagged-reach] es=%d pn=%d:", es->id, pn->id);
            for (auto &kv : reaches) {
              fprintf(stderr, " cs%d(%s,a%d,t%d)->{", kv.first->id, kv.first->sym->name ? kv.first->sym->name : "?", kv.first->static_arity, (int)is_tuple_instance_cs(kv.first));
              for (Fun *f : kv.second) fprintf(stderr, "%d ", f->sym->id);
              fprintf(stderr, "}");
            }
            fprintf(stderr, "\n");
            for (AEdge *e : *edges) if (e && e->to) {
              fprintf(stderr, "    edge fun=%d keys:", e->fun ? e->fun->sym->id : -1);
              form_MPositionAVar(x, e->args) if (x->key && x->key->is_positional() && x->key->pos.n)
                fprintf(stderr, " %ld%s", (long)Position2int(x->key->pos[0]), e->to->args.get(x->key) ? "" : "(no formal)");
              fprintf(stderr, "\n");
            }
          }
          // Two untagged receivers that reach different functions and that
          // no header test separates. Codegen tests a list or tuple header
          // (codegen_common.cc's poly_dispatch_layout_plan and the arity
          // plan): a tuple's fixed arity, a fixed-arity tuple against a
          // dynamic one (static_arity -1), and a list against a tuple.
          auto header_separates = [](CreationSet *a, CreationSet *b) {
            bool ta = is_tuple_instance_cs(a), tb = is_tuple_instance_cs(b);
            bool la = a->sym == sym_list, lb = b->sym == sym_list;
            if ((ta && lb) || (la && tb)) return true;
            return ta && tb && a->static_arity != b->static_arity;
          };
          bool differ = false;
          for (auto &a : reaches)
            for (auto &b : reaches)
              if (a.first != b.first && a.second != b.second && !header_separates(a.first, b.first)) differ = true;
          if (differ)
            for (auto &kv : reaches) untagged_amb.set_add(kv.first);
        }
        if (untagged_amb.n) {
          backtrack_untagged(es, pn, brecvs, untagged_amb, edges);
          continue;
        }
        if (!ambiguous || pn->rvals.n < 2) continue;
        // The receiver: rvals[1] for a direct send; for a bound-method call
        // (`x.m(...)` is lowered as `(x.m)(...)`, rvals[0] a closure) it is
        // the closure's bound value.
        Vec<AVar *> recvs;
        recvs.add(make_AVar(pn->rvals[1], es));
        AVar *callee = make_AVar(pn->rvals[0], es);
        {
          Vec<AVar *> bound;  // ifa/221: a bound-site marker's receivers too
          bound_receivers(callee, es, bound);
          for (AVar *bv : bound) recvs.add(bv);
        }
        int named = 0;
        Sym *amb_sym = nullptr;
        int amb_n = 0;
        for (AVar *recv : recvs) {
          if (!recv || !recv->out) continue;
          // The receiver's untagged syms holding two or more CreationSets.
          Vec<Sym *> syms;
          for (CreationSet *c : recv->out->sorted)
            if (c && c->sym && c->sym->type_kind != Type_RECORD && c->sym != sym_closure) {
              int k = 0;
              for (CreationSet *c2 : recv->out->sorted) if (c2 && c2->sym == c->sym) ++k;
              if (k > 1) syms.set_add(c->sym);
            }
          if (!syms.n) continue;
          amb_sym = syms.v[0];
          amb_n = recv->out->sorted.n;
          // The confluence is a CONTOUR (AGENTS.md): a CreationSet whose
          // member or element channel holds two of the receiver's
          // CreationSets of an ambiguous sym. Found directly rather than by
          // walking `backward`: a bound-method receiver gets its value
          // through make_period_closure, which leaves no backward link to
          // the member it was read from.
          auto holds_both = [&](AVar *av) {
            if (!av || !av->out) return false;
            for (Sym *sy : syms) {
              int k = 0;
              for (CreationSet *c : av->out->sorted)
                if (c && c->sym == sy && recv->out->sorted.in(c)) ++k;
              if (k > 1) return true;
            }
            return false;
          };
          for (CreationSet *ocs : fa->css) {
            if (!ocs || !ocs->sym || ocs->sym == sym_closure) continue;
            bool hit = false;
            for (AVar *mv : ocs->vars) if (holds_both(mv)) { hit = true; break; }
            if (!hit && ocs->added_element_var && ocs->sym->element && ocs->sym->element->var)
              hit = holds_both(unique_AVar(ocs->sym->element->var, ocs));
            if (hit && dispatch_named.set_add(ocs)) ++named;
          }
        }
        if (!amb_sym) continue;
        if (!named && es->fun)
          for (MPosition *mp : es->fun->positional_arg_positions) {
            AVar *fv = es->args.get(mp);
            if (!fv || !fv->out || !fv->out->type || fv->out->type->sorted.n < 2) continue;
            Sym *cls = nullptr;
            bool one_class = true;
            for (CreationSet *c : fv->out->type->sorted) {
              if (!c || !c->sym || c->sym->type_kind != Type_RECORD) { one_class = false; break; }
              if (!cls) cls = c->sym;
              else if (cls != c->sym) { one_class = false; break; }
            }
            if (one_class && per_cs_formals.set_add(fv)) ++named;
          }
        if (dbg_ut && reported_ut.insert({es->id, pn->id}).second)
          fprintf(stderr, "[untagged] %s: %d contours, receiver %s x%d -> names %d CreationSet(s)\n",
                  (es->fun && es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?", edges->n,
                  amb_sym->name ? amb_sym->name : "?", amb_n, named);
      }
      // pyc issues/224: an isinstance codegen cannot decide is the same
      // demand. FA folds isinstance per CreationSet (fa_prims.cc); when the
      // operand holds members the class test accepts AND members it rejects,
      // and an accepted one carries no class tag, codegen has nothing to test
      // at run time (cg_isinstance_tag_targets refuses). `isinstance(n.value,
      // str)` over `A`s holding an int and a str is the shape: backtracking
      // the operand reaches A's per-value CreationSets and the formal `n`,
      // which is split per receiver CreationSet so each contour folds.
      //
      // And a FIELD READ whose result has no representation, while what
      // each receiver CreationSet holds does: `node.value is None` over
      // Constants holding an int, a str, None, ... reads them all into one
      // cell. The irrepresentable union is the demand; the read merged
      // several receivers' members, so the same backtrack names the formal
      // to split per receiver CreationSet. A union with no such confluence
      // names nothing.
      // The ambiguity is between the VALUES that reached the operand, so the
      // walk is seeded with its own CreationSets and its direct
      // predecessors': a member holding the literal `1` has that constant's
      // CreationSet, while the operand that read it may hold the type-level
      // `int` one. Matching the walk by type instead followed every int in
      // the program and named unrelated formals (sunfish stopped compiling).
      //
      // `amb` is a SET (set_add): backtrack_untagged asks it set_in. Filled
      // with add() it was a list, and past 8 members set_in's hash probe
      // missed whichever ones the ids' layout put elsewhere (issues/226).
      auto seed = [](AVar *a, Vec<CreationSet *> &amb) {
        auto add = [&](AVar *v) {
          if (v && v->out)
            for (CreationSet *c : v->out->sorted)
              if (c && c->sym && c->sym != sym_nil_type) amb.set_add(c);
        };
        add(a);
        for (AVar *b : a->backward) add(b);
        if (a->lvalue) add(a->lvalue);
      };
      if (es->fun)
        for (PNode *pn : es->fun->fa_send_PNodes) {
          if (!pn || !pn->prim || !es->live_pnodes.set_in(pn)) continue;
          if (pn->prim->index == P_prim_period && pn->lvals.n) {
            AVar *r = make_AVar(pn->lvals[0], es);
            if (!r->out || r->out->sorted.n < 2) continue;
            ATypeRepr rr = atype_repr(r->out);
            if (!rr.irrepresentable() && !rr.nil_numeric_irrepresentable()) continue;
            Vec<CreationSet *> amb;
            seed(r, amb);
            Vec<AVar *> brecvs;
            brecvs.add(r);
            backtrack_untagged(es, pn, brecvs, amb, nullptr);
            continue;
          }
          if (pn->prim->index != P_prim_isinstance || pn->rvals.n < 2) continue;
          AVar *thing1 = make_AVar(pn->rvals[pn->rvals.n - 2], es);
          AVar *thing2 = make_AVar(pn->rvals[pn->rvals.n - 1], es);
          if (!thing1->out || !thing2->out || thing1->out->sorted.n < 2) continue;
          if (if1->callback->provably_constant_isinstance(thing1, es, pn)) continue;
          int n = 0, yes = 0, untagged_yes = 0, nils = 0;
          Vec<CreationSet *> amb;
          for (CreationSet *c1 : thing1->out->sorted) {
            if (!c1 || !c1->sym) continue;
            ++n;
            if (c1->sym == sym_nil_type) { ++nils; continue; }
            bool accepted = false;
            for (CreationSet *c2 : thing2->out->sorted)
              if (c2 && c2->sym && c2->sym->meta_type && c2->sym->meta_type->implementors.in(c1->sym->type))
                accepted = true;
            if (accepted) {
              ++yes;
              if (c1->sym->type_kind != Type_RECORD) ++untagged_yes;
            }
            amb.add(c1);
          }
          if (!untagged_yes || yes == n || yes + nils == n) continue;
          amb.clear();
          seed(thing1, amb);
          Vec<AVar *> brecvs;
          brecvs.add(thing1);
          backtrack_untagged(es, pn, brecvs, amb, nullptr);
        }
    }
  }
  // pyc issues/226: a copy whose field cannot be represented. The copy is
  // made once in its contour, so its CreationSet cannot be partitioned; the
  // values met in the formal the copy reads, when that holds several
  // CreationSets of the class whose fields differ. `Constant.__deepcopy__`
  // with an int Constant and a str one in `self`: each gets its own part.
  // Two of them must be representable and differ, or the mix was made
  // upstream of this contour and splitting here settles nothing.
  // Asked of the content itself, so it needs no dispatch on the copy.
  // A formal the untagged backtrack named goes first: it may settle this.
  if (higher_stages_idle && !per_cs_formals.n) {
    for (CreationSet *cs : fa->css) {
      if (!cs || !cs->sym || cs->sym->type_kind != Type_RECORD) continue;
      Vec<AVar *> bad;
      for (AVar *iv : cs->vars) if (iv && elem_irrepresentable(iv)) bad.add(iv);
      if (!bad.n) continue;
      for (AVar *d : cs->defs) {
        PNode *pn = d && d->var ? d->var->def : nullptr;
        if (!pn || !pn->prim || pn->prim->index != P_prim_copy || !d->contour_is_entry_set || !pn->rvals.n) continue;
        EntrySet *es = (EntrySet *)d->contour;
        AVar *src = make_AVar(pn->rvals[pn->rvals.n - 1], es);
        for (MPosition *mp : es->fun->positional_arg_positions) {
          AVar *fv = es->args.get(mp);
          if (!fv || !fv->out || (fv != src && !src->backward.in(fv))) continue;
          Vec<CreationSet *> *same = new Vec<CreationSet *>;
          bool others = false, differ = false;
          for (CreationSet *c : fv->out->type->sorted) {
            if (!c || !c->sym) continue;
            if (c->sym == cs->sym) same->set_add(c);
            else others = true;
          }
          if (same->set_count() < 2) continue;
          for (AVar *iv : bad) {
            AType *t0 = nullptr;
            for (CreationSet *c : *same) {
              AVar *m = c ? iv->var->avars.get(c) : nullptr;
              if (!m || !m->out || elem_irrepresentable(m)) continue;
              if (!t0) t0 = m->out->type;
              else if (t0 != m->out->type) differ = true;
            }
          }
          if (differ && per_cs_formals.set_add(fv) && others) per_cs_named.put(fv, same);
        }
      }
    }
  }
  for (AVar *fv : per_cs_formals) {
    cur_split_subkind = "UNTAGGED_DISPATCH";
    split_edges_one_step = true;
    split_edges_named = fv ? per_cs_named.get(fv) : nullptr;
    int r = fv ? split_edges(fv, 0, 0) : 0;
    split_edges_named = nullptr;
    split_edges_one_step = false;
    cur_split_subkind = nullptr;
    if (r) {
      if (dbg_ut)
        fprintf(stderr, "[untagged] split es=%d fun=%s per receiver CreationSet (%d)\n",
                ((EntrySet *)fv->contour)->id,
                (((EntrySet *)fv->contour)->fun && ((EntrySet *)fv->contour)->fun->sym->name)
                    ? ((EntrySet *)fv->contour)->fun->sym->name : "?",
                fv->out->type->sorted.n);
      analyze_again = 1;
    }
  }
  // ifa/231: a union of tuples of one length, some position of which holds,
  // over all of them, what cannot be represented or dispatched: a list of
  // `(str, list)` and `(list, str)`. Each tuple is fine and so is a value
  // holding either; the demand is one read further in, as for a union of
  // containers below. The positions are `cs->vars`, in order.
  // A position may hold tuples in turn, `((str, list), (list, str))`, and
  // then the demand is another read in; `asked` ends a tuple that holds
  // itself.
  std::function<bool(AType *, std::set<AType *> &)> positions_demanded = [&](AType *t, std::set<AType *> &asked) {
    if (!t || t->sorted.n < 2 || !asked.insert(t).second) return false;
    Vec<CreationSet *> tups;
    int arity = -1;
    for (CreationSet *c : t->sorted)
      if (c && is_tuple_instance_cs(c) && c->static_arity > 0) {
        if (arity >= 0 && c->static_arity != arity) return false;  // the caller's arity test
        arity = c->static_arity;
        if (c->vars.n < arity) return false;
        tups.add(c);
      }
    if (tups.n < 2) return false;
    for (int i = 0; i < arity; i++) {
      Vec<CreationSet *> held;
      for (CreationSet *c : tups)
        if (AVar *p = c->vars.v[i])
          if (p->out && p->out->type)
            for (CreationSet *h : p->out->type->sorted) if (h) held.set_add(h);
      if (held.set_count() < 2) continue;
      AType *u = make_AType(held);
      ATypeRepr r = atype_repr(u);
      if (r.irrepresentable() || r.nil_numeric_irrepresentable() || sos_atype_dispatch_demanded(u)) return true;
      if (positions_demanded(u, asked)) return true;
    }
    return false;
  };
  auto tuple_positions_demanded = [&](AVar *v) {
    std::set<AType *> asked;
    return v && v->out && v->out->type && positions_demanded(v->out->type, asked);
  };
  auto member_irrep_or_dispatch = [&](AVar *v, bool include_dispatch) {
    if (!v || !v->out) return false;
    ATypeRepr r = atype_repr(v->out);
    if (r.irrepresentable() || r.element_irrepresentable() || r.nil_numeric_irrepresentable()) return true;
    if (v->out->type && v->out->type->sorted.n >= 2) {
      int arity0 = -2;
      Vec<CreationSet *> elem_css;
      int n_cont = 0;
      for (CreationSet *c : v->out->type->sorted) {
        if (c && is_tuple_instance_cs(c) && c->static_arity >= 0) {
          if (arity0 == -2) arity0 = c->static_arity;
          else if (arity0 != c->static_arity) return true;
        }
        if (c && c->added_element_var && c->sym && c->sym->element && c->sym->element->var) {
          ++n_cont;
          if (AVar *ev = unique_AVar(c->sym->element->var, c))
            if (ev->out && ev->out->type)
              for (CreationSet *ec : ev->out->type->sorted)
                if (ec) elem_css.set_add(ec);
        }
      }
      if (n_cont >= 2 && elem_css.set_count() >= 2) {
        AType *eu = make_AType(elem_css);
        ATypeRepr er = atype_repr(eu);
        if (er.irrepresentable() || er.nil_numeric_irrepresentable() ||
            (include_dispatch && sos_atype_dispatch_demanded(eu)))
          return true;
      }
    }
    return include_dispatch && (sos_dispatch_demanded(v) || tuple_positions_demanded(v));
  };
  // ifa/196: an irrepresentable member or positional literal slot (`cs->vars`)
  // or a member/element holding receivers/callees of an unresolved multi-Fun
  // dispatch (distinct non-None targets), gated on `higher_stages_idle`.
  Vec<CreationSet *> member_named;
  if (higher_stages_idle) {
    sos_build_demand();
    for (CreationSet *cs : fa->css) {
      if (!cs || !cs->sym) continue;
      for (AVar *v : cs->vars) {
        if (member_irrep_or_dispatch(v, true)) member_named.set_add(cs);
        if (sos_dispatch_demanded(v)) dispatch_named.set_add(cs);
      }
      if (cs->added_element_var && cs->sym->element && cs->sym->element->var) {
        AVar *ev = unique_AVar(cs->sym->element->var, cs);
        if (sos_dispatch_demanded(ev) || tuple_positions_demanded(ev)) dispatch_named.set_add(cs);
      }
    }
  }
  Vec<CreationSet *> css;
  for (CreationSet *cs : tc_cs_dropped)
    if (cs && fa->css_set.set_in(cs)) css.set_add(cs);
  for (CreationSet *cs : field_named)
    if (cs && cs->sym) css.set_add(cs);
  for (CreationSet *cs : dispatch_named)
    if (cs && cs->sym) css.set_add(cs);
  for (CreationSet *cs : member_named)
    if (cs && cs->sym) css.set_add(cs);
  const int from_confluence = css.set_count();
  // ifa/143: add every live CreationSet carrying its own demand, so the
  // rung does not depend on TYPE_CONFLUENCE having seen it. PYC_CSDEMAND=0
  // restores the confluence-only candidate set, for attributing a change
  // to this clause rather than guessing at it.
  static int csdemand = -1;
  if (csdemand < 0) {
    cchar *dv = getenv("PYC_CSDEMAND");
    csdemand = dv ? atoi(dv) : 1;
  }
  if (csdemand)
    for (CreationSet *cs : fa->css)
      if (cs && cs->sym && !css.set_in(cs) && cs_elem_irrepresentable(cs)) {
        css.set_add(cs);
        if (dbg)
        {
          fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s DEMAND-ADDED defs=%d", analysis_pass, cs->id,
                  cs->sym->name ? cs->sym->name : "?", cs->defs.set_count());
          for (AVar *d : cs->defs) if (d) {
            EntrySet *de = d->contour_is_entry_set ? (EntrySet *)d->contour : nullptr;
            fprintf(stderr, " | def var=%s in=%s",
                    (d->var && d->var->sym && d->var->sym->name) ? d->var->sym->name : "(anon)",
                    (de && de->fun && de->fun->sym && de->fun->sym->name) ? de->fun->sym->name : "?");
          }
          // ifa/133: which MEMBERS does each creation point flow into?
          // If the demanded CS's defs reach DIFFERENT members, the member is
          // a partition the demand can be moved to.
          if (getenv("IFA_DBG_MEMBER")) {
            for (AVar *d : cs->defs) if (d) {
              Vec<AVar *> seen, work; seen.set_add(d); work.add(d);
              fprintf(stderr, "\n      def av=%d reaches members:", d->id);
              for (int i = 0; i < work.n && i < 20000; i++)
                for (AVar *f : work.v[i]->forward) if (f && seen.set_add(f)) {
                  work.add(f);
                  if (!f->contour_is_entry_set && f->contour != GLOBAL_CONTOUR && f->var &&
                      f->var->sym && f->var->sym->name) {
                    CreationSet *oc = (CreationSet *)f->contour;
                    fprintf(stderr, " %s.%s",
                            (oc && oc->sym && oc->sym->name) ? oc->sym->name : "?", f->var->sym->name);
                  }
                }
            }
          }
          AVar *pe = unique_AVar(cs->sym->element->var, cs);
          fprintf(stderr, " elem=");
          if (pe && pe->out && pe->out->type)
            for (CreationSet *c : pe->out->type->sorted)
              if (c && c->sym) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
          fprintf(stderr, "\n");
        }
      }
  // Which candidates carry a DEMAND, as opposed to a fact. A type confluence
  // on a CreationSet is a fact; an irrepresentable element or a violation
  // that names it is a demand. Only a demand may split an EntrySet below
  // (ESBLOCK) -- see the gate there. Grown by the backtrack: an upstream
  // CreationSet nominated from a demanded one carries its demand.
  //
  // "Named by a violation" is the violation's backward reach, the walk the
  // PYC_VIOLCS clause above does -- computed here regardless of that flag,
  // which decides whether those CreationSets become CANDIDATES; this only
  // decides whether a candidate that is already here carries a demand.
  //
  // ONE walk seeded by every violation, not one per violation: only the
  // union of what they reach is used, and early passes carry thousands of
  // transient violations (hq2x: 4434 on pass 1). Per-violation walks made
  // the split stages 100x slower there (0.015 s -> 1-4 s a pass).
  Vec<CreationSet *> viol_reach;
  {
    Vec<AVar *> seen, work;
    for (ATypeViolation *v : fa->type_violations)
      if (v && v->av && seen.set_add(v->av)) work.add(v->av);
    for (int i = 0; i < work.n; i++) {
      if (higher_stages_idle && work.v[i]->container && seen.set_add(work.v[i]->container))
        work.add(work.v[i]->container);
      for (AVar *b : work.v[i]->backward)
        if (b && seen.set_add(b)) {
          work.add(b);
          if (!b->contour_is_entry_set && b->contour != GLOBAL_CONTOUR)
            if (CreationSet *bcs = (CreationSet *)b->contour) viol_reach.set_add(bcs);
        }
    }
  }
  Vec<CreationSet *> demanded;
  for (CreationSet *cs : css)
    if (cs && cs->sym && (viol_reach.set_in(cs) || field_named.set_in(cs) || dispatch_named.set_in(cs) ||
                          member_named.set_in(cs) || cs_elem_irrepresentable(cs)))
      demanded.set_add(cs);
  // ifa/152: BACKTRACK THE DEMAND. Every candidate gathered above was
  // nominated because the union is observed AT it; a candidate with one
  // creation point has nothing to partition and declines below. Walk the
  // value flow backward from its content and nominate the nearest
  // CreationSet that has several. See `csbacktrack_enabled`.
  if (csbacktrack_enabled()) {
    Vec<CreationSet *> declining;
    for (CreationSet *cs : css)
      if (cs && cs->sym && cs_live_defs(cs) < 2) declining.set_add(cs);
    for (CreationSet *cs : declining) {
      if (!cs) continue;
      Vec<AVar *> content;
      cs_content_avars_both(cs, content);
      // The OFFENDING TYPES: what the demanded content actually holds. An
      // upstream CreationSet is only nominated if it SUPPLIES one of them.
      // Without this the backward walk nominates whatever the value flow
      // happens to pass through -- on chull it offered 49 CreationSets
      // including `Vector` and `__tuple_iter__`, which have no bearing on the
      // {Vertex, Edge} union at all. "Backtrack the demand" means follow the
      // demand's OWN types; a walk that ignores them is splitting by reach,
      // which is arbitrary however well it converges.
      Vec<CreationSet *> want;
      for (AVar *c : content)
        if (c && c->out && c->out->type)
          for (CreationSet *w : c->out->type->sorted)
            if (w) want.set_add(w);
      Vec<AVar *> seen, work;
      for (AVar *c : content)
        if (c && seen.set_add(c)) work.add(c);
      for (int i = 0; i < work.n && i < 20000; i++)
        for (AVar *b : work.v[i]->backward)
          if (b && seen.set_add(b)) {
            work.add(b);
            if (b->contour_is_entry_set || b->contour == GLOBAL_CONTOUR) continue;
            CreationSet *bcs = (CreationSet *)b->contour;
            if (!bcs || !bcs->sym || bcs == cs) continue;
            if (!fa->css_set.set_in(bcs) || css.set_in(bcs)) continue;
            if (getenv("IFA_DBG_BACKTRACK") && cs_live_defs(bcs) >= 2)
              fprintf(stderr, "  BTREACH p=%d from cs=%d -> cs=%d sym=%s defs=%d\n", analysis_pass, cs->id, bcs->id,
                      bcs->sym->name ? bcs->sym->name : "?", cs_live_defs(bcs));
            if (cs_live_defs(bcs) < 2) continue;
            Vec<AVar *> bcontent;
            cs_content_avars_both(bcs, bcontent);
            bool supplies = false;
            for (AVar *bc : bcontent)
              if (bc && bc->out && bc->out->type) {
                for (CreationSet *w : bc->out->type->sorted)
                  if (w && want.set_in(w)) { supplies = true; break; }
                if (supplies) break;
              }
            if (!supplies) {
              if (getenv("IFA_DBG_BACKTRACK"))
                fprintf(stderr, "  BTREJECT p=%d from cs=%d -> cs=%d sym=%s (supplies none)\n", analysis_pass,
                        cs->id, bcs->id, bcs->sym->name ? bcs->sym->name : "?");
              continue;
            }
            css.set_add(bcs);
            if (demanded.set_in(cs)) demanded.set_add(bcs);
            ++bt_noms_this_pass;
            bt_noms_set_this.set_add(bcs);
            if (dbg)
              fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s BACKTRACKED from cs=%d defs=%d\n", analysis_pass,
                      bcs->id, bcs->sym->name ? bcs->sym->name : "?", cs->id, cs_live_defs(bcs));
          }
    }
    // ifa/215: a type violation is a demand too, and its own types say
    // what to look for. `chr(v)` refusing `str` names no CreationSet: the
    // list that supplies the str is a CreationSet several creation points
    // share (`bytes([])`'s `[]` and `parts = []` in list.__pyc_tobytes__,
    // start-merged), and its element, {str}, is representable, so no
    // other clause makes it a candidate. Walk back from the violating AVar
    // and nominate the NEAREST CreationSet with two or more live creation
    // points whose content supplies the offending type (`v->type`, what
    // the operation refused): the violation decides whether to split, the
    // walk only which CreationSet. The walk stops at a nominated
    // CreationSet; one further upstream is the next pass's question.
    //
    // Gated on higher_stages_idle, as the violation reach above is: early
    // passes carry thousands of transient violations.
    if (higher_stages_idle) {
      Vec<AVar *> vseen;
      for (ATypeViolation *v : fa->type_violations) {
        if (!v || !v->av || !v->type || !v->type->type) continue;
        if (!vseen.set_add(v->av)) continue;
        Vec<CreationSet *> want;
        for (CreationSet *w : v->type->type->sorted)
          if (w) want.set_add(w);
        if (!want.n) continue;
        Vec<AVar *> seen, work;
        seen.set_add(v->av);
        work.add(v->av);
        for (int i = 0; i < work.n && i < 20000; i++) {
          AVar *y = work.v[i];
          if (!y->contour_is_entry_set && y->contour != GLOBAL_CONTOUR) {
            CreationSet *bcs = (CreationSet *)y->contour;
            if (bcs && bcs->sym && fa->css_set.set_in(bcs) && cs_live_defs(bcs) >= 2) {
              Vec<AVar *> bcontent;
              cs_content_avars_both(bcs, bcontent);
              bool supplies = false;
              for (AVar *bc : bcontent)
                if (bc && bc->out && bc->out->type) {
                  for (CreationSet *w : bc->out->type->sorted)
                    if (w && want.set_in(w)) { supplies = true; break; }
                  if (supplies) break;
                }
              if (supplies) {
                bool fresh = !demanded.set_in(bcs);
                css.set_add(bcs);
                demanded.set_add(bcs);
                if (fresh) ++bt_noms_this_pass;
                if (fresh) bt_noms_set_this.set_add(bcs);
                if (dbg)
                  fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s VIOLATION-BACKTRACKED from av=%d defs=%d\n",
                          analysis_pass, bcs->id, bcs->sym->name ? bcs->sym->name : "?", v->av->id, cs_live_defs(bcs));
                continue;  // nearest: do not walk past it
              }
            }
          }
          for (AVar *b : y->backward)
            if (b && seen.set_add(b)) work.add(b);
        }
      }
    }
  }
  if (dbg)
    fprintf(stderr, "[csdefsplit] p=%d ENTER candidates=%d (confluence=%d demand=%d)\n", analysis_pass,
            css.set_count(), from_confluence, css.set_count() - from_confluence);
  if (!css.n) return 0;
  css.set_to_vec();
  qsort_by_id(css);
  owner_chain_deferred.clear();
  // CreationSets a copy was handed back to on this pass (copy_source_cs).
  // Their types and flow graph do not describe the newcomer until the next
  // pass re-derives them, so partitioning one now would only put it out again.
  Vec<CreationSet *> took_copy;
  for (CreationSet *cs : css) {
    if (!cs->sym || took_copy.set_in(cs)) continue;
    // `defs` is a set-Vec: its backing store holds nulls, so copy out the
    // live entries before sorting (qsort_by_id on the sparse form
    // segfaults -- ifa/133's probe notes).
    Vec<AVar *> defs;
    for (AVar *d : cs->defs)
      if (d && d->cs_map && d->cs_map->get(cs->sym) == cs) defs.add(d);
    // ifa/129 third clause, FEASIBILITY PROBE. A CreationSet with ONE
    // creation point and an irrepresentable element cannot be split by
    // creation point -- there is nothing to partition. The separation has
    // to come from splitting the EntrySet that OWNS the creation point, so
    // the site duplicates and gives the next pass two defs.
    //
    // Whether that is possible is a question about the owning ES's
    // formals: `decide_entry_set_split` groups the ES's in-edges by the
    // type at a target AVar, so a split exists iff some formal's callers
    // DISAGREE. Deciding is side-effect-free (split_ess_for_type decides
    // then applies separately), so this measures without changing
    // anything.
    if (getenv("IFA_DBG_THIRD") && defs.n == 1) {
      AVar *d = defs.v[0];
      if (d && d->contour_is_entry_set) {
        EntrySet *des = (EntrySet *)d->contour;
        int formals = 0, splittable = 0;
        cchar *last_why = "-";
        if (des && des->fun) {
          form_Map(MapElemMPositionVarPair, mp, des->fun->args) {
            Var *fv = mp->value;
            if (!fv || !fv->sym) continue;
            AVar *fav = make_AVar(fv, des);
            if (!fav) continue;
            ++formals;
            if (decide_entry_set_split(fav, SPLIT_TYPE, SPLIT_VALUE)) ++splittable;
            else last_why = dec_why;
          }
        }
        fprintf(stderr, "[third] p=%d cs=%d sym=%s es=%d fun=%s edges=%d formals=%d splittable=%d why=%s\n",
                analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", des ? des->id : -1,
                (des && des->fun && des->fun->sym && des->fun->sym->name) ? des->fun->sym->name : "?",
                des ? des->edges.n : -1, formals, splittable, last_why);
      }
    }
    // ifa/129 third clause -- split the owning EntrySet by CALL SITE for an
    // irrepresentable element on one creation point -- was PYC_CSCALLSITE.
    // Modes 1 and 3 fanned, mode 2 measured a corpus-wide wash; deleted
    // (ifa/146).
    // ifa/129: PYC_ESDEFS1 (a violation on a defs==1 CreationSet climbs to
    // the contour that makes its site occur once and splits it by argument
    // types) was inert on all 77 corpus programs (sweep
    // check__PYC_ESDEFS1_1__e254f017+dcb2b1b0); deleted by ifa/146.
    if (defs.n < 2) {
      if (csowner_enabled() && (demanded.set_in(cs) || cs_elem_irrepresentable(cs)) &&
          split_owner_of_demanded(cs, dbg || getenv("IFA_DBG_CSOWNER"), higher_stages_idle)) {
        analyze_again = 1;
        continue;
      }
      // ifa/222: the demand is an irrepresentable element sustained by the
      // receiver cycle, not any demand on the CS (that version added ~1,000
      // CreationSets a pass on shedskin and never converged, issues/196).
      if (cs_elem_irrepresentable(cs) &&
          split_self_supported_receiver(cs, dbg || getenv("IFA_DBG_SELFSUPPORT"))) {
        analyze_again = 1;
        continue;
      }
      // ifa/156: a channel written both an int and a float, on a contour
      // with ONE creation point. Nothing on
      // the CreationSet side can be partitioned, so the site itself has to
      // occur twice: climb to the nearest contour with more than one
      // caller and split it by which numeric kind each caller's result
      // carries into the mixed channel. The flow graph is built over the
      // mixed channels ONLY, so the parts are the int writes and the float
      // writes, and a caller agreeing with another on both stays with it.
      //
      // Only when no higher stage acted this pass, as with the field-mix
      // demand above and for the same reason: an int/float union that type
      // splitting is still separating is not yet the program's. Measured on
      // sunfish at pass 0: `__range_iter__.i`, `__dict_items_iter__._len`
      // and a `_ReNode` contour carrying members of other classes all read
      // as int/float mixes, and splitting `_ReNode`'s `__new__` on it cost
      // 21 EntrySets and 83 CreationSets for no change in any verdict.
      if (csnumsplit_enabled() && higher_stages_idle && defs.n == 1 && defs.v[0] && defs.v[0]->contour_is_entry_set &&
          defs.v[0]->contour != GLOBAL_CONTOUR) {
        Vec<AVar *> mix;
        cs_numeric_mix_content(cs, mix);
        if (mix.n) {
          int hops = 0;
          EntrySet *target = es_climb_to_choice((EntrySet *)defs.v[0]->contour, &hops);
          if (dbg)
            fprintf(stderr, "[csnumsplit] p=%d cs=%d sym=%s mixed=%d es=%d -> es=%d (%s, hops=%d)\n", analysis_pass,
                    cs->id, cs->sym->name ? cs->sym->name : "?", mix.n, ((EntrySet *)defs.v[0]->contour)->id,
                    target ? target->id : -1,
                    target && target->fun && target->fun->sym && target->fun->sym->name ? target->fun->sym->name : "?",
                    hops);
          AmbiguousReads reads;
          CSFlowGraph *g = build_cs_flow_graph_over(cs, mix, kCallMatchNumeric, &reads);
          if (target && split_es_by_call_site(target, mix.v[0], dbg, g)) {
            analyze_again = 1;
            continue;
          }
          if (split_es_at_union_origin(cs, reads, mix.v[0], dbg)) {
            analyze_again = 1;
            continue;
          }
        }
      }
      // ifa/196: generalize the defs==1 factory climb beyond numeric mixes to
      // any demanded CreationSet (e.g. list.__mul__ for `[None] * n`, or
      // __pyc_generator__.__new__ for generators). Only when higher stages are
      // idle, and over the demanded channels with the call-/receiver-matched
      // walk so callers' writes stay attributed to their own calls.
      // pyc issues/225: the single creation point sits in a contour shared
      // by several related classes (a hoisted union: `dict.__init__`'s self
      // for dict and its subclasses), so every class's instance gets this
      // one container. Partition that formal by class; each class's
      // creation point is then its own and route 4 can tell them apart.
      // The hoist is what keeps that union merged. (Before the hoist was the
      // default this ran only under it: with stage 0 splitting these formals
      // itself it was redundant, and cost ast_bridge 47 s -> over 900 s.)
      // A closure is not such a container: a bound method carrying a
      // hoisted `self` is the polymorphism the hoist keeps, and its calls
      // dispatch on that union.
      if (cs->sym != sym_closure && higher_stages_idle && defs.n == 1 && demanded.set_in(cs) && defs.v[0] && defs.v[0]->contour_is_entry_set &&
          defs.v[0]->contour != GLOBAL_CONTOUR) {
        if (partition_own_self(cs, (EntrySet *)defs.v[0]->contour, dbg)) {
          analyze_again = 1;
          continue;
        }
      }
      if (higher_stages_idle && defs.n == 1 && demanded.set_in(cs) && defs.v[0] && defs.v[0]->contour_is_entry_set &&
          defs.v[0]->contour != GLOBAL_CONTOUR) {
        Vec<AVar *> all_c, dch;
        cs_content_avars_both(cs, all_c);
        for (AVar *c : all_c)
          if (member_irrep_or_dispatch(c, true)) dch.add(c);
        if (!dch.n) cs_content_avars(cs, dch);
        if (dch.n) {
          int hops = 0;
          EntrySet *target = es_climb_to_choice((EntrySet *)defs.v[0]->contour, &hops);
          AmbiguousReads reads;
          CSFlowGraph *g = build_cs_flow_graph_over(cs, dch, kCallMatchNumeric, &reads);
          if (target && split_es_by_call_site(target, dch.v[0], dbg, g)) {
            analyze_again = 1;
            continue;
          }
          if (split_es_at_union_origin(cs, reads, dch.v[0], dbg)) {
            analyze_again = 1;
            continue;
          }
        }
      }
      if (dbg)
        fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d DECLINED (single creation point)\n", analysis_pass,
                cs->id, cs->sym->name ? cs->sym->name : "?", defs.n);
      continue;
    }
    // ifa/146: partition only a candidate that carries a DEMAND. A
    // candidate nominated by a type CONFLUENCE alone (tc_cs_dropped) says
    // "this CreationSet holds a union", which is a fact; `demanded` is the
    // set something observed and could not proceed on (a violation's reach,
    // a mixed field write, an untagged dispatch, an irrepresentable element,
    // and whatever the backtrack reached from those). The rungs above for a
    // single creation point already ask for a demand; this one did not.
    //
    // Measured 2026-10-13, one binary, corpus `check` A/B
    // (check__default__7b644df7+14447c89 vs
    // check__PYC_CSDEMANDONLY_1__7b644df7+14447c89): verdicts identical on
    // all 77 programs, warning counts too. Contours a wash, moving in both
    // directions (EntrySets 31,081 -> 31,094, CreationSets 120,849 ->
    // 120,841, container CSs 2,732 -> 2,735; rubik2 -35 CSs, plcfrs +45).
    // So the fact-driven partition was not earning its keep. ifa/170 step 3
    // also needs it gone: it re-split every merged pair (`confluence=28
    // demand=0`).
    // A front end can make the fact a demand (holds_content_demanded).
    if (!demanded.set_in(cs) && !holds_content_demanded(cs)) {
      if (dbg)
        fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d DECLINED (confluence only, no demand)\n",
                analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", defs.n);
      continue;
    }
    // The RIPENESS WAIT was removed 2026-09-07, with the cap that
    // justified it. Its recorded rationale in ifa/133 was explicitly
    // paired to the cap -- "`sha`'s cs=1054 carries defs=18 at pass 1 --
    // over the cap -- but only defs=6 by the time it ripens. Waiting does
    // not merely find a safe moment; it lets the def count settle into the
    // cap's range. The cap and the wait are complementary." With no cap
    // there is no range to settle into, so the stated purpose is void by
    // construction.
    //
    // It was also actively harmful, because a finer rung firing RESET the
    // count. Measured on `bh`: cs=1180 (defs=8, element union {Body, str})
    // reached offers=1 and 2, then the ladder split it and the counter
    // restarted -- twice, at p=0-2 and again at p=27-29 -- so the rung
    // never acted on the CreationSet that needed it. On `sudoku4` the wait
    // is the whole difference between compiling and failing with
    // `'str' is blind-cast to 'set'` (ifa/123).
    //
    // Corpus, flag arm, both at this tree: WITH the wait, 5 programs
    // diverge from the default (adding sudoku4) at 3269 container CSs;
    // WITHOUT it, 4 diverge at 3260. Strictly better on both metrics.
    //
    // "Finer rungs first" is NOT lost: the ladder below runs before
    // wholesale separation in this very function, so routes 1 and 3 still
    // get first refusal on every candidate, every pass. What is gone is
    // only the three-pass DEFERRAL, which asked the coarsest rung to wait
    // on a clock rather than on the finer rungs actually declining.
    // ifa/133 step 5: the finer rungs first. Wholesale is shedskin's route
    // 4 and belongs LAST -- it gives every creation point its own contour
    // where routes 1 and 3 separate the same conflict into two, which is
    // where the corpus-wide +191 CreationSets came from.
    // Hoisted out of the ladder gate below: the wholesale partition needs
    // the same graph to group creation points (ifa/144), so build it once.
    CSFlowGraph *g = build_cs_flow_graph(cs);
    if (csladder_enabled() && g) {
      // Bit-selectable while measuring: 1 = route 1 only, 2 = route 3 only,
      // 3 = both. Lets a regression be attributed to a rung.
      //
      // shedskin's demand test, and the point of the whole ladder
      // (infer.py:1526): `if len(csites) + len(emptycsites) == 1: continue`.
      // One creation site means nothing MERGED here, so there is nothing to
      // separate and no split is justified at any rung.
      if (g->csites.set_count() + g->emptycsites.set_count() > 1) {
        if ((csladder_enabled() & 1) && cs_ladder_no_confusion(g, dbg)) { analyze_again = 1; continue; }
        if ((csladder_enabled() & 2) && cs_ladder_path_partition(g, dbg)) { analyze_again = 1; continue; }
      }
    }
    qsort_by_id(defs);  // determinism: the harness asserts identical output
    // ifa/144: PARTITION by the distinction the demand names. Do not FAN.
    //
    // This used to read "the first creation point keeps the CreationSet;
    // every other one gets its own" -- one contour per creation point,
    // unconditionally. But the demand that reaches this rung says only
    // "these must be separated". It never says "all N are mutually
    // distinct", and answering it that way is a fan whose partition size is
    // a COUNT OF CREATION POINTS rather than the distinction demanded --
    // the same defect as the deleted `PYC_RECVFAN`, inside a rung whose
    // gate is legitimate.
    //
    // Measured on `bh` before this change: 25 mints from two parents (16
    // `Vec3` from cs=1244, 9 `list` from cs=1180), leaving 18 of 20 `Vec3`
    // contours byte-identical across all 29 members and four `list`
    // contours identically `[str Body]`. They differed only in their DEF
    // line -- which creation point made them, i.e. provenance.
    //
    // The grouping key is a creation point's ASSIGN-SET SIGNATURE: which of
    // the CSFlowGraph's assign sets its backflow path lies on. Two creation
    // points on exactly the same assign sets cannot be told apart by any
    // element-type test that reaches here, so separating them is
    // unjustified. That is demand deciding COMPATIBILITY, not provenance
    // deciding identity.
    //
    // With no flow graph the signature is empty for every def, so they form
    // ONE group and the rung declines. That is deliberate: a non-container
    // CreationSet has no element channel, `build_cs_flow_graph` returns
    // null, and the old code fanned it with no information at all. Refusing
    // to partition when nothing names a partition is the rule this stage
    // exists to serve.
    //
    // Where NO flow graph exists there is no signature, every def lands in
    // one group, and the rung would decline. That was measured and it is a
    // RETREAT, not a fix: a non-container CreationSet has no element
    // channel, so `build_cs_flow_graph` returns null for every plain class,
    // and declining turns the fan into nothing at all. On `bh`, 15 of 17
    // declines were "no flow graph". Corpus, flag arm, vs the default:
    //
    //   fan (old)               4 programs differ   3281 container CS (-12%)
    //   partition everywhere    8 programs differ   2375 (-37%)
    //   partition + fan (=2)    5 programs differ   2328 (-38%)
    //
    // So mode 2 is the default: partition where the demand names groups,
    // fall back to the fan where nothing does. It carries the SAME number
    // of regressions as the old fan (bh, chull, kanoodle, rdb vs bh,
    // kanoodle, quameon, rdb), returns `quameon` to parity, makes
    // `sudoku5` compile and run where the DEFAULT cannot compile it at all,
    // and takes three times the contours off.
    //
    // ifa/146 C, 2026-09-08: `PYC_CSDEFPART` and its fan REMOVED. The
    // partition is now the only behaviour.
    //
    // The flag existed because the partition had no grouping key for a
    // NON-container CreationSet -- `build_cs_flow_graph` read only the
    // element channel, so it returned null for every plain class and mode 2
    // fell back to the per-creation-point fan. Mode 1 (decline instead) was
    // measured and cost five corpus programs, which is why the fan was kept.
    //
    // `cs_content_avars` fixes the cause instead: a plain class's content is
    // its MEMBERS, so the graph is built over `cs->vars` when there is no
    // element channel. With a real key the fan is never reached -- measured
    // on `bh`, route-4 mints 24 -> 7 with ZERO fan splits, and `Vec3` lands
    // on the same 6 contours the fan produced, by a demand-driven partition
    // rather than an arbitrary one.
    Vec<AVar *> moved;
    {
      // The signature is only meaningful for a def the graph actually
      // covers. `g->csites` (path nodes with no incoming edge) and
      // `cs->defs` are DIFFERENT AVar sets and can be disjoint -- the
      // CSFLOW probe prints that as `in_defs=0`. When they are, every def
      // scores an empty signature, they all collapse into one group, and
      // the rung declines having learned nothing. That is not "these are
      // indistinguishable", it is "this graph does not describe these
      // defs", and the two must not produce the same answer.
      //
      // Caught by a 5-line repro that the old fan compiles and the first
      // version of this partition did not:
      //
      //     a = []; a.append(1)
      //     b = []; b.append("x")
      //     print(a[0], b[0])
      //
      // `cs=983 defs=6 sets=3 csites=2 (in_defs=0)` -- three assign sets
      // that plainly separate `int64` from `str`, and not one of the six
      // defs on any path. Declining there merged two lists the program
      // keeps apart.
      std::vector<std::string> sig((size_t)defs.n);
      int informative = 0;
      // issues/128: the content key needs at least TWO assign sets to say
      // anything about content. With one set the signature is a single bit --
      // "is this def on the path of the only set" -- and the partition it
      // names is path membership, not element type. The KEY line below
      // reports it: on chull, p=0 groups 20 defs on `sets=1`, p=1 repeats it,
      // and `sets=6` first appears at p=2.
      //
      // A one-bit key (`sets=1`) looks arbitrary -- it fires whenever any def
      // is on the single set's path, with no content information in it -- and
      // requiring `keys.n >= 2` before using the content key was TRIED and
      // REMOVED (`PYC_CSKEYSETS`, issues/128). It suppresses the behaviour
      // exactly as intended (p=0/p=1 then report `groups=1 informative=0`)
      // and the corpus says do not:
      //
      //   flip          compile_fail 7  warns 33  container CS 2138/629 = 3.40
      //   flip + gate   compile_fail 7  warns 33  container CS 2267/617 = 3.67
      //
      // +129 CreationSets and a worse ratio for no compensating change -- same
      // failures, same programs, same warning count -- and chull still fails
      // identically. So the early coarse partition is doing real work even
      // though its key carries no element information: it pre-splits cheaply
      // and the later informative passes then have less to separate. Do not
      // "fix" this without re-measuring those two rows.
      for (int i = 0; i < defs.n; i++)
        if (g)
          for (int k = 0; k < g->keys.n; k++) {
            bool on = g->paths.v[k]->set_in(defs.v[i]);
            sig[(size_t)i] += on ? '1' : '0';
            if (on) informative = 1;
          }
      // Group id per def, assigned in id order so the partition is stable.
      std::vector<int> gid((size_t)defs.n, -1);
      int ngroups = 0;
      auto regroup = [&]() {
        for (size_t i = 0; i < gid.size(); i++) gid[i] = -1;
        ngroups = 0;
        for (int i = 0; i < defs.n; i++) {
          for (int j = 0; j < i; j++)
            if (sig[(size_t)j] == sig[(size_t)i]) { gid[(size_t)i] = gid[(size_t)j]; break; }
          if (gid[(size_t)i] < 0) gid[(size_t)i] = ngroups++;
        }
      };
      regroup();
      // issues/128: how many ASSIGN SETS the signature is built from. The
      // signature is one bit per set ("is this def on a path contributing to
      // set k"), so with ONE set the key is a single bit and the partition it
      // names is "on the path" vs "not" -- which has nothing to do with the
      // element types the defs will eventually hold. At pass 0 under
      // start-merged that is the usual state, and a grouping made there fuses
      // defs that later turn out to differ, unrecoverably.
      if (dbg)
        fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s KEY sets=%d defs=%d groups=%d informative=%d\n",
                analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", g ? g->keys.n : 0, defs.n, ngroups,
                informative);
      // ifa/133: PYC_CSMEMBER (a MEMBER key -- which instance variables a
      // creation point reaches -- and, mode 2, a construction-time slot key)
      // fixed no program and cost +828 EntrySets / +2899 CreationSets
      // (sweeps check__PYC_CSMEMBER_{1,2}__e254f017+dcb2b1b0, identical);
      // deleted by ifa/146.
      // ifa/156: the NUMERIC key, when the content key names one group and
      // a channel is written both an int and a float. Built over the mixed
      // channels only, with the call-, receiver- and object-matched walk, so
      // a creation point is on a key's path only if that numeric kind can
      // actually reach ITS objects. The blind content walk cannot say that:
      // on the enumerate shape both Point creation points sit behind one
      // list contour and every path reaches both.
      bool by_numeric = false;
      if (ngroups < 2 && csnumsplit_enabled() && higher_stages_idle) {
        Vec<AVar *> mix;
        cs_numeric_mix_content(cs, mix);
        CSFlowGraph *gn = mix.n ? build_cs_flow_graph_over(cs, mix, kCallMatchNumeric) : nullptr;
        if (gn && gn->keys.n >= 2) {
          std::vector<std::string> nsig((size_t)defs.n);
          for (int i = 0; i < defs.n; i++)
            for (int k = 0; k < gn->keys.n; k++) nsig[(size_t)i] += gn->paths.v[k]->set_in(defs.v[i]) ? '1' : '0';
          sig.swap(nsig);
          regroup();
          if (ngroups >= 2) {
            g = gn;
            informative = 1;
            by_numeric = true;
            if (dbg)
              fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d NUMERIC-KEY -> %d groups\n", analysis_pass,
                      cs->id, cs->sym->name ? cs->sym->name : "?", defs.n, ngroups);
          } else {
            sig.swap(nsig);
            regroup();
          }
        }
      }
      // ifa/196: the same matched walk over irrepresentable channels (`dch`)
      // when the blind content walk collapses to one group (e.g. a record
      // whose other members share writers across defs, such as
      // `__pyc_generator__` after its `defs == 1` `__new__` split).
      if (ngroups < 2 && higher_stages_idle) {
        Vec<AVar *> all_c, dch;
        cs_content_avars_both(cs, all_c);
        for (AVar *c : all_c)
          if (member_irrep_or_dispatch(c, true)) dch.add(c);
        CSFlowGraph *gd = dch.n ? build_cs_flow_graph_over(cs, dch, kCallMatchNumeric) : nullptr;
        if (gd && gd->keys.n >= 2) {
          std::vector<std::string> dsig((size_t)defs.n);
          for (int i = 0; i < defs.n; i++)
            for (int k = 0; k < gd->keys.n; k++) dsig[(size_t)i] += gd->paths.v[k]->set_in(defs.v[i]) ? '1' : '0';
          sig.swap(dsig);
          regroup();
          if (ngroups >= 2) {
            g = gd;
            informative = 1;
            if (dbg)
              fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d DEMAND-MATCH-KEY -> %d groups\n", analysis_pass,
                      cs->id, cs->sym->name ? cs->sym->name : "?", defs.n, ngroups);
          } else {
            sig.swap(dsig);
            regroup();
          }
        }
        // ifa/231: the same key per CHANNEL. Two tuples `(int, str)` and
        // `(str, int)` both write an int and a str, so the types alone put
        // them on the same assign sets; which position holds which tells
        // them apart. (split_owner_of_demanded keys an owner's member slots
        // for the same reason.)
        if (ngroups < 2 && dch.n >= 2) {
          CSFlowGraph *gc = build_cs_flow_graph_over(cs, dch, kCallMatchNumeric, nullptr, true);
          std::vector<std::string> csig((size_t)defs.n);
          for (int i = 0; i < defs.n; i++)
            for (int k = 0; k < gc->keys.n; k++) csig[(size_t)i] += gc->paths.v[k]->set_in(defs.v[i]) ? '1' : '0';
          sig.swap(csig);
          regroup();
          if (ngroups >= 2) {
            g = gc;
            informative = 1;
            if (dbg)
              fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d CHANNEL-KEY -> %d groups\n", analysis_pass,
                      cs->id, cs->sym->name ? cs->sym->name : "?", defs.n, ngroups);
          } else {
            sig.swap(csig);
            regroup();
          }
        }
      }
      // ifa/232: the key per channel over ALL the content, where the one above
      // takes the channels a demand names as mixed. `W(Box(t, [1]))` and
      // `W(Box([2], t))` demand Box apart, but both its fields hold pointers,
      // so neither is mixed.
      if (ngroups < 2 && higher_stages_idle) {
        Vec<AVar *> all_c;
        cs_content_avars(cs, all_c);
        CSFlowGraph *gc =
            all_c.n >= 2 ? build_cs_flow_graph_over(cs, all_c, kCallMatchFlowGraph, nullptr, true) : nullptr;
        if (gc && gc->keys.n >= 2) {
          std::vector<std::string> csig((size_t)defs.n);
          for (int i = 0; i < defs.n; i++)
            for (int k = 0; k < gc->keys.n; k++) csig[(size_t)i] += gc->paths.v[k]->set_in(defs.v[i]) ? '1' : '0';
          sig.swap(csig);
          regroup();
          if (ngroups >= 2) {
            g = gc;
            informative = 1;
            if (dbg)
              fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d CHANNEL-KEY over all content -> %d groups\n",
                      analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", defs.n, ngroups);
          } else {
            sig.swap(csig);
            regroup();
          }
        }
      }
      if (!informative) {
        // No def is on any path: the graph names no partition of THESE
        // defs, so there is nothing to act on. Declining is correct --
        // fanning here is what ifa/146 C removed.
        if (dbg)
          fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d DECLINED (flow graph covers none of the defs)\n",
                  analysis_pass, cs->id, cs->sym->name ? cs->sym->name : "?", defs.n);
        continue;
      }
      if (ngroups < 2) {
        if (csowner_enabled() && (demanded.set_in(cs) || cs_elem_irrepresentable(cs)) &&
            split_owner_of_demanded(cs, dbg || getenv("IFA_DBG_CSOWNER"), higher_stages_idle)) {
          analyze_again = 1;
          continue;
        }
        // ifa/231: several creation points, all in one contour that related
        // classes share (`self.ks = []; self.vs = []` in an `__init__` a base
        // and its subclass both run): no owner can be separated until each
        // class has its own. As for a single creation point, above.
        if (cs->sym != sym_closure && higher_stages_idle && defs.v[0]->contour_is_entry_set &&
            defs.v[0]->contour != GLOBAL_CONTOUR) {
          bool one_contour = true;
          for (AVar *d : defs) if (d->contour != defs.v[0]->contour) one_contour = false;
          if (one_contour && partition_own_self(cs, (EntrySet *)defs.v[0]->contour, dbg)) {
            analyze_again = 1;
            continue;
          }
        }
        // ifa/133: "every creation point on the same assign sets" is not
        // "these are indistinguishable" -- it is frequently "a contour they
        // all pass through is SHARED, so the walk cannot tell them apart".
        // Split that contour, so this partition becomes possible on the
        // next pass. CLAUDE.md's dependency, in the direction it states it:
        // the ES split is a MEANS to separate creation points.
        // Only on a DEMAND. Splitting an EntrySet to make a partition
        // possible is justified by something unable to proceed, never by a
        // union merely existing. Measured on `hq2x`: a backtrack from
        // `range`/`PPM` CreationSets that had only type confluences reached a
        // list, and this rung split its `append` contour every pass forever
        // (es=531 <-> es=578) in a program with no violations and no element
        // confluence at all -- 101 passes, 383 s, where the partition was
        // never needed (output byte-identical to CPython with it off). At
        // HEAD the two `append` edges also carried different literals, and
        // the constant leak (ifa/169) kept them apart by accident.
        if (esblock_enabled() && g && defs.n > 1 && demanded.set_in(cs)) {
          if (EntrySet *bes = find_blocking_es(cs, g, defs, dbg))
            if (split_blocking_es(cs, bes, defs, elem_av_for_demand(cs), dbg)) {
              analyze_again = 1;
              continue;
            }
        }
        // ifa/176: undo a parent-first JOIN on demand. When every creation
        // point is the SAME allocation site (one Var) in different contours of
        // one function, the CreationSet is shared only because parent-first
        // routed a split child's allocation into its parent's contour. The
        // demand on the CS itself (an irrepresentable element) is what that
        // rule waits for; the assign-set partition cannot see it when the
        // fusion makes every level write the same union (one key). The
        // demand decides WHETHER; the contour only names WHICH part.
        // A violation that reaches the CreationSet is a demand too, when
        // every creation point is in a contour the constant demand split
        // (`same_constant` on a record field: langwb's Calc units, which no
        // longer need a CreationSet per contour). Not any violation: on pyc
        // that undid joins its programs rely on (itertools_more,
        // pathlib_glob).
        auto const_split_defs = [&]() {
          for (AVar *d : defs)
            if (!d->contour_is_entry_set || !es_wants_any_constants((EntrySet *)d->contour)) return false;
          return true;
        };
        if (csjoinsplit_enabled() && defs.n > 1 &&
            (cs_elem_irrepresentable(cs) ||
             (joinviol_enabled() && viol_reach.set_in(cs) && const_split_defs()))) {
          bool one_site = true;
          Vec<void *> ctrs;
          for (AVar *d : defs) {
            if (d->var != defs.v[0]->var || !d->contour_is_entry_set) { one_site = false; break; }
            ctrs.set_add(d->contour);
          }
          if (one_site && ctrs.set_count() == defs.n) {
            Vec<AVar *> moved;
            Vec<CreationSet *> j_ncs;
            for (int i = 1; i < defs.n; i++) {
              CreationSet *ncs = new CreationSet(cs);
              ncs->split = cs;
              if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
              defs.v[i]->cs_map->put(cs->sym, ncs);
              moved.set_add(defs.v[i]);
              j_ncs.add(ncs);
              if (dbg)
                fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s JOINSPLIT def av=%d es=%d -> cs=%d\n", analysis_pass,
                        cs->id, cs->sym->name ? cs->sym->name : "?", defs.v[i]->id, ((EntrySet *)defs.v[i]->contour)->id,
                        ncs->id);
            }
            Vec<AVar *> new_defs;
            cs->defs.set_difference(moved, new_defs);
            cs->defs.move(new_defs);
            if (html_telemetry_on()) {
              for (int i = 1; i < defs.n; i++) {
                Vec<AVar *> single_def;
                single_def.add(defs.v[i]);
                html_record_cs_split(fa, cur_split_stage, "PARENT_FIRST_JOINSPLIT", cs, j_ncs.v[i - 1], true, single_def,
                                     "parent-first join split", cs, defs.v[i]);
              }
            }
            analyze_again = 1;
            continue;
          }
        }
        // ifa/157: "SPLIT COARSER AND LET THE ANALYSIS RE-DERIVE" WAS TRIED
        // HERE AND IS DEAD. Keep the result, not the lever.
        //
        // The demand at this point is real -- an element union with no
        // representation, on a contour that HAS several creation points, with
        // every key the partitioner owns saying "one group". Measured on
        // `sudoku4` cs=1849: 6 creation points (4 contours of `cross`'s
        // `[a+b for a in A for b in B]` plus two __pyc__ builtins), identical
        // assign-set signature `0100000000010`, element {str, set, list},
        // ELEMCONF SEPARABLE-UNRELATED. CLAUDE.md's corollary says a merge you
        // cannot undo is a reason to split coarser and let the analysis
        // re-derive, so PYC_CSFAN gave each creation point its own contour.
        //
        // It fires once, at p=1, on the start-merged parent (defs=26) and
        // yields 26 contours that EVERY ONE still carries the whole union --
        // turning one splittable defs=6 contour into 26 unsplittable defs=1
        // ones, which is ifa/133's residual family, manufactured. sudoku4:
        // warnings 39 -> 61, errors 0 -> 1.
        //
        // The reason is visible in `append`'s contours. Without the fan,
        // `append/es=560` has self=[list#1849] and writes `set` while
        // `es=561` has self=[list#1849] and writes `str` -- two contours, one
        // receiver CS, so both land in one element channel. With the fan,
        // `append/es=630` has self=[list#1010,#1656,#1678,#1679,#1680,#2392]:
        // ONE method contour over SIX receiver CreationSets, re-merging on the
        // next pass exactly what the fan just separated.
        //
        // And splitting THOSE per receiver CS does not rescue it either.
        // `CSM_ELEMENT_CS` (PYC_CSM=2) never runs on sudoku4 -- the cascade
        // gate, ifa/157 -- and forcing it to run with the gate lifted leaves
        // the element confluences BYTE-IDENTICAL (6 confluences, 1 separable,
        // 5 fused, both arms) while errors go 0 -> 9. So the shared
        // container-method receiver union is not the whole re-merge either.
        //
        // Both levers were deleted rather than defaulted off (ifa/146's
        // non-monotone diagnostic). What is still true is that the CS has to
        // split; what is not yet known is a key that names the partition.
        if (dbg)
          fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s defs=%d DECLINED (1 group: %s)\n", analysis_pass, cs->id,
                  cs->sym->name ? cs->sym->name : "?", defs.n,
                  g ? "every creation point on the same assign sets" : "no flow graph, nothing names a partition");
        continue;
      }
      // The group holding the first def keeps the CreationSet; each other
      // group gets ONE new contour shared by all its creation points.
      std::vector<CreationSet *> gcs((size_t)ngroups, nullptr);
      std::vector<bool> gcs_is_new((size_t)ngroups, false);
      gcs[(size_t)gid[0]] = cs;
      for (int i = 0; i < defs.n; i++) {
        if (gcs[(size_t)gid[(size_t)i]] == cs) continue;  // stays with the parent
        if (!gcs[(size_t)gid[(size_t)i]]) {
          // A new contour, shared by the group. Joining an existing CS whose
          // element equals the group's (shedskin's "reuse contour") was
          // PYC_CSDEFREUSE, deleted: it regressed sudoku5 and sunfish
          // (ifa/074, ifa/146).
          bool unsettled = false;
          CreationSet *ncs = copy_source_cs(defs.v[i], cs, &unsettled);
          for (int j = i + 1; ncs && j < defs.n; j++)
            if (gid[(size_t)j] == gid[(size_t)i] && copy_source_cs(defs.v[j], cs, &unsettled) != ncs) ncs = nullptr;
          if (ncs == cs || (!ncs && unsettled && !higher_stages_idle)) {
            gcs[(size_t)gid[(size_t)i]] = cs;  // stays with the parent until the types settle
            continue;
          }
          if (!ncs) {
            ncs = new CreationSet(cs);
            ncs->split = cs;
            if (cur_split_stage >= 0 && cur_split_stage < FA::kNumFAPassStages) ++fa->dbg_stage_csmint[cur_split_stage];
            gcs_is_new[(size_t)gid[(size_t)i]] = true;
          } else if (dbg)
            fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s copy av=%d -> its source cs=%d\n", analysis_pass, cs->id,
                    cs->sym->name ? cs->sym->name : "?", defs.v[i]->id, ncs->id);
          gcs[(size_t)gid[(size_t)i]] = ncs;
        }
        CreationSet *ncs = gcs[(size_t)gid[(size_t)i]];
        defs.v[i]->cs_map->put(cs->sym, ncs);
        if (!gcs_is_new[(size_t)gid[(size_t)i]]) {
          ncs->defs.set_add(defs.v[i]);
          took_copy.set_add(ncs);
        }
        moved.set_add(defs.v[i]);
        if (dbg)
          fprintf(stderr, "[csdefsplit] p=%d cs=%d sym=%s def av=%d -> cs=%d (group %d/%d sig=%s)\n", analysis_pass,
                  cs->id, cs->sym->name ? cs->sym->name : "?", defs.v[i]->id, ncs->id, gid[(size_t)i], ngroups,
                  sig[(size_t)i].c_str());
        log(LOG_SPLITTING, "SPLIT CS BY DEF %d %s -> %d (av %d group %d)\n", cs->id,
            cs->sym->name ? cs->sym->name : "", ncs->id, defs.v[i]->id, gid[(size_t)i]);
      }
      if (moved.n) {
        Vec<AVar *> new_defs;
        cs->defs.set_difference(moved, new_defs);
        cs->defs.move(new_defs);
        if (html_telemetry_on()) {
          cchar *sk = by_numeric ? "CS_NUMERIC_KEY" : "CS_ASSIGN_SET_KEY";
          for (int grp = 0; grp < ngroups; grp++) {
            if (!gcs[(size_t)grp] || gcs[(size_t)grp] == cs) continue;
            Vec<AVar *> g_defs;
            cchar *g_sig = nullptr;
            for (int i = 0; i < defs.n; i++) {
              if (gid[(size_t)i] == grp) {
                g_defs.add(defs.v[i]);
                if (!g_sig) g_sig = sig[(size_t)i].c_str();
              }
            }
            html_record_cs_split(fa, cur_split_stage, sk, cs, gcs[(size_t)grp], gcs_is_new[(size_t)grp], g_defs, g_sig, cs, nullptr);
          }
        }
        analyze_again = 1;
      }
    }
  }
  if (!analyze_again)
    for (CreationSet *cs : owner_chain_deferred)
      if (split_owner_of_demanded(cs, dbg || getenv("IFA_DBG_CSOWNER"), true, true, nullptr)) analyze_again = 1;
  return analyze_again;
}



// ifa/196: dispatch-demand helpers shared by Route 4 (CS_DEF_PARTITION).
// Rebuilt once per Route 4 pass.
static std::vector<Vec<CreationSet *>> sos_poly_recvs;
static std::vector<Vec<CreationSet *>> sos_poly_callees;
static std::vector<std::map<CreationSet *, uintptr_t>> sos_poly_tsig;
static void sos_build_demand() {
  sos_poly_callees.clear();
  sos_poly_recvs.clear();
  sos_poly_tsig.clear();
  for (EntrySet *es : fa->ess) {
    if (!es) continue;
    for (int mi = 0; mi < es->out_edge_map.n; mi++) {
      PNode *pn = es->out_edge_map.v[mi].key;
      Vec<AEdge *> *edges = es->out_edge_map.v[mi].value;
      if (!pn || !edges || edges->n < 2 || !pn->rvals.n) continue;
      Vec<Fun *> funs;
      for (AEdge *e : *edges) if (e && e->fun) funs.set_add(e->fun);
      if (funs.set_count() < 2) continue;
      Vec<AVar *> recvs;
      if (pn->rvals.n > 1) recvs.add(make_AVar(pn->rvals[1], es));
      AVar *callee = make_AVar(pn->rvals[0], es);
      {
        Vec<AVar *> bound;  // ifa/221: a bound-site marker's receivers too
        bound_receivers(callee, es, bound);
        for (AVar *bv : bound) recvs.add(bv);
      }
      if (callee->out) {
        Vec<CreationSet *> fs;
        for (CreationSet *c : callee->out->sorted) if (c && c->sym) fs.set_add(c);
        if (fs.set_count() > 1) sos_poly_callees.push_back(fs);
      }
      for (AVar *r : recvs) {
        if (!r || !r->out || r->out->sorted.n < 2) continue;
        Vec<CreationSet *> rs;
        for (CreationSet *c : r->out->sorted) if (c && c->sym && c->sym != sym_closure) rs.set_add(c);
        if (rs.set_count() > 1) {
          sos_poly_recvs.push_back(rs);
          std::map<CreationSet *, std::set<Fun *>> tg;
          for (AEdge *e : *edges) if (e && e->fun)
            for (int j = 0; j < e->filtered_args.n; j++) {
              AVar *xv = e->filtered_args.v[j].key ? e->filtered_args.v[j].value : nullptr;
              if (xv && xv->out)
                for (CreationSet *c : xv->out->sorted) if (c && rs.set_in(c)) tg[c].insert(e->fun);
            }
          std::map<CreationSet *, uintptr_t> sig;
          for (auto &kv : tg) {
            uintptr_t h = 0;
            for (Fun *fn : kv.second) h = h * 1000003u + (uintptr_t)fn->id;
            sig[kv.first] = h;
          }
          sos_poly_tsig.push_back(sig);
        }
      }
    }
  }
}
static bool sos_callee_demanded(AVar *av) {
  if (!av || !av->out) return false;
  for (Vec<CreationSet *> &fs : sos_poly_callees) {
    int k = 0;
    for (CreationSet *c : av->out->sorted)
      if (c && fs.set_in(c) && ++k > 1) return true;
  }
  return false;
}
static bool sos_atype_dispatch_demanded(AType *t) {
  if (!t) return false;
  for (size_t i = 0; i < sos_poly_recvs.size(); i++) {
    Vec<CreationSet *> &rs = sos_poly_recvs[i];
    std::set<uintptr_t> sigs;
    for (CreationSet *c : t->sorted)
      if (c && rs.set_in(c)) {
        if (c->sym == sym_nil_type) continue;
        auto it = sos_poly_tsig[i].find(c);
        sigs.insert(it == sos_poly_tsig[i].end() ? 0 : it->second);
      }
    if (sigs.size() > 1) return true;
  }
  return false;
}
static bool sos_dispatch_demanded(AVar *av) {
  if (!av || !av->out) return false;
  return sos_atype_dispatch_demanded(av->out) || sos_callee_demanded(av);
}

// ifa/157 PROBE (IFA_DBG_RETCONF): a confluence does NOT come from nowhere.
//
// Stage 1 drops 83-87% of its confluences at `census.tc_skip_rval` -- an ES-contoured
// value that is not a formal and not a return, so the one actuator it has
// ("split an EntrySet on a formal") does not apply. That describes where the
// demand is OBSERVED. It says nothing about where the union came FROM, and a
// union at `r = f(x)` has exactly one source: the callee contours that
// returned into it (`flow_vars(ee->to->rets[i], ee->rets.v[i])`, fa.cc:4523).
//
// So classify every skipped rvalue by its writers, and in particular ask
// whether the callee returns DISAGREE. If two callee contours return int and
// float, the union is separable by acting at the call. If every callee
// already returns the union, the demand backtracks further in and acting here
// would be acting at the symptom.

// ifa/157: and the demand's ACTUATOR. A return confluence from several Funs is
// an unresolved dispatch, and in single-dispatch OOP exactly one argument
// position decides which Fun runs. Find the position whose type is a union of
// several class syms and ask what KIND of AVar holds it -- because that is
// what says whether stage 1 could already act.

// ifa/157: the union at a dispatch receiver came from somewhere too. Walk the
// writers back -- following only those that still CARRY a union, the way
// ifa/152 walks the CreationSet side -- and report where the walk lands.
// There are exactly two actuators in the analysis: split an EntrySet on a
// FORMAL (stage 1), or partition a CreationSet (route 4). If the walk reaches
// neither, no mechanism in pyc can act on this demand at all.

static int avar_is_union(AVar *a) {
  if (!a || !a->out) return 0;
  Vec<Sym *> syms;
  for (CreationSet *c : a->out->type->sorted)
    if (c && c->sym && c->sym != sym_nil_type) syms.set_add(c->sym);
  return syms.set_count() >= 2;
}

static AVar *walk_to_actuator(AVar *start, int count) {
  Vec<AVar *> seen, work;
  work.add(start);
  seen.set_add(start);
  int hops = 0;
  while (work.n && hops < 32) {
    Vec<AVar *> next;
    ++hops;
    for (AVar *a : work) {
      for (AVar *x : a->backward) if (x) {
        if (!avar_is_union(x)) continue;          // this writer is not responsible
        if (!seen.set_add(x)) continue;           // already walked
        if (!x->contour_is_entry_set) {           // route 4's actuator
          if (count) ++census.wk_cs, census.wk_hops_cs += hops;
          return x;
        }
        if (x->var && x->var->is_formal) {        // stage 1's actuator
          if (count) ++census.wk_formal, census.wk_hops_formal += hops;
          return x;
        }
        next.add(x);
      }
    }
    work.clear();
    work.move(next);
  }
  // Exhausted rather than capped: no writer upstream still carries a union, so
  // the union is CREATED at the frontier -- several single-typed writers
  // meeting. That is the classic confluence and it is actionable in its own
  // right; capped is the walk giving up.
  if (count) { if (work.n) ++census.wk_cap; else ++census.wk_join; }
  return nullptr;
}

// ifa/157: WHICH KIND OF DISPATCH is ambiguous? Python has three, and they
// have different fixes, so "N candidate Funs" is not yet a diagnosis.
//
// The model is `find_visible_functions` (if1/pattern.cc:1477). `args[0]` --
// MPosition 1, the first of `positional_arg_positions` -- is the CALLEE
// position, and its content decides which mechanism resolved the call:
//
//   `cs->sym->fun` SET    a function VALUE. One such CS is a static call;
//                         several is dispatch through a function variable or
//                         closure, and the fix is separating that variable.
//   `cs->sym->fun` UNSET  a NAME. `visible_functions(cs->sym)` gives the
//                         candidate set and the remaining positions narrow it
//                         by type -- class-based dispatch. The fix is
//                         separating whichever position does the narrowing.
//
// And for the name case, WHICH position narrows matters. Position 2 is the
// receiver, which is Python's single dispatch. A later position narrowing
// means pyc resolved on a non-receiver argument -- multi-method dispatch,
// which Python does not have, so that would be a modelling artifact and not
// a property of the program.
Vec<AType *> dk_recv_types;  // DISTINCT receiver unions: one merge, or many?

static void classify_dispatch_kind(AVar *av) {
  if (!av->contour_is_entry_set) return;
  EntrySet *caller = (EntrySet *)av->contour;
  for (AEdge *e : caller->out_edges) {
    if (!e || !e->rets.in(av) || !e->match || !e->match->fun) continue;
    Vec<MPosition *> &pp = e->match->fun->positional_arg_positions;
    if (!pp.n) continue;
    AVar *a0 = e->args.get(pp.v[0]);
    if (!a0 || !a0->out) continue;
    int fnvals = 0, names = 0;
    for (CreationSet *c : a0->out->type->sorted)
      if (c && c->sym) (c->sym->fun ? fnvals : names)++;
    if (fnvals && !names) {
      if (fnvals < 2)
        ++census.dk_static;
      else
        ++census.dk_funvar, census.dk_funvar_syms += fnvals;
      return;
    }
    // A NAME at the callee position: class-based. Which position narrows?
    for (int i = 1; i < pp.n; i++) {
      AVar *a = e->args.get(pp.v[i]);
      if (!a || !a->out) continue;
      Vec<Sym *> syms;
      for (CreationSet *c : a->out->type->sorted)
        if (c && c->sym && c->sym != sym_nil_type) syms.set_add(c->sym);
      if (syms.set_count() < 2) continue;
      if (i == 1) {
        ++census.dk_recv, census.dk_recv_syms += syms.set_count();
        dk_recv_types.set_add(a->out->type);
        if (classes_are_related(syms)) ++census.dk_recv_related;
        if (getenv("IFA_DBG_RETCONF_V") && census.dk_recv < 16) {
          fprintf(stderr, "  [kind] recv of %s: %s classes:",
                  (e->fun && e->fun->sym && e->fun->sym->name) ? e->fun->sym->name : "?",
                  classes_are_related(syms) ? "RELATED(hoist)" : "UNRELATED(split)");
          for (Sym *sy : syms) if (sy) fprintf(stderr, " %s", sy->name ? sy->name : "?");
          fprintf(stderr, "\n");
        }
      } else
        ++census.dk_arg;
      return;
    }
    ++census.dk_nonarrow;
    return;
  }
  ++census.dk_noedge;
}

static void classify_dispatch_receiver(AVar *av) {
  if (!av->contour_is_entry_set) return;
  EntrySet *caller = (EntrySet *)av->contour;
  Vec<AEdge *> mine;
  for (AEdge *e : caller->out_edges)
    if (e && e->rets.in(av)) mine.add(e);
  if (!mine.n) { ++census.rv_noedge; return; }
  // The discriminating position: one whose actual holds several distinct
  // class syms. Report the FIRST such, which in single dispatch is the
  // receiver.
  for (AEdge *e : mine) {
    if (!e->match || !e->match->fun) continue;
    for (MPosition *pos : e->match->fun->positional_arg_positions) {
      AVar *a = e->args.get(pos);
      if (!a || !a->out) continue;
      Vec<Sym *> syms;
      for (CreationSet *c : a->out->type->sorted)
        if (c && c->sym && c->sym != sym_nil_type) syms.set_add(c->sym);
      if (syms.set_count() < 2) continue;
      if (!a->contour_is_entry_set)
        ++census.rv_cs;
      else if (a->var && a->var->is_formal)
        ++census.rv_formal;
      else {
        ++census.rv_local;
        (void)walk_to_actuator(a, 1);
      }
      if (getenv("IFA_DBG_RETCONF_V") && census.rv_formal + census.rv_local + census.rv_cs < 24) {
        fprintf(stderr, "  [recv] av=%d edges=%d kind=%s var=%s in=%s syms=%d\n", av->id, mine.n,
                !a->contour_is_entry_set ? "CS" : ((a->var && a->var->is_formal) ? "FORMAL" : "local"),
                (a->var && a->var->sym && a->var->sym->name) ? a->var->sym->name : "(anon)",
                (a->contour_is_entry_set && ((EntrySet *)a->contour)->fun && ((EntrySet *)a->contour)->fun->sym &&
                 ((EntrySet *)a->contour)->fun->sym->name)
                    ? ((EntrySet *)a->contour)->fun->sym->name : "(cs)",
                syms.set_count());
      }
      return;
    }
  }
  ++census.rv_none;
}

static void classify_rval_confluence(AVar *av) {
  Vec<AVar *> rets;      // writers that are a callee's return value
  Vec<EntrySet *> ess;   // the contours those returns live in
  Vec<Fun *> funs;
  int local = 0, other = 0;
  for (AVar *x : av->backward) if (x) {
    if (!x->out->type->n) continue;
    if (x->contour_is_entry_set && x->contour != av->contour && is_return_value(x)) {
      rets.add(x);
      EntrySet *xes = (EntrySet *)x->contour;
      ess.set_add(xes);
      if (xes->fun) funs.set_add(xes->fun);
    } else if (x->contour == av->contour)
      ++local;
    else
      ++other;
  }
  if (!rets.n) { if (local && !other) ++census.rc_local; else ++census.rc_other; return; }
  if (ess.set_count() < 2) { ++census.rc_ret_one; return; }
  AType *first = nullptr;
  int differ = 0;
  for (AVar *r : rets) {
    if (!first) { first = r->out->type; continue; }
    if (r->out->type != first) { differ = 1; break; }
  }
  if (!differ) { ++census.rc_ret_same; return; }
  ++census.rc_ret_differ;
  if (funs.set_count() > 1) ++census.rc_differ_nfun; else ++census.rc_differ_1fun;
  classify_dispatch_receiver(av);
  classify_dispatch_kind(av);
  if (getenv("IFA_DBG_RETCONF_V") && census.rc_ret_differ < 30) {
    fprintf(stderr, "[retconf] p=%d av=%d var=%s in=%s ess=%d funs=%d\n", analysis_pass, av->id,
            (av->var && av->var->sym && av->var->sym->name) ? av->var->sym->name : "(anon)",
            (av->contour_is_entry_set && ((EntrySet *)av->contour)->fun && ((EntrySet *)av->contour)->fun->sym &&
             ((EntrySet *)av->contour)->fun->sym->name)
                ? ((EntrySet *)av->contour)->fun->sym->name : "?",
            ess.set_count(), funs.set_count());
    for (AVar *r : rets) {
      EntrySet *xes = (EntrySet *)r->contour;
      fprintf(stderr, "    <- %s/es%d:", (xes->fun && xes->fun->sym && xes->fun->sym->name) ? xes->fun->sym->name : "?",
              xes->id);
      for (CreationSet *c : r->out->type->sorted) if (c && c->sym)
        fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
      fprintf(stderr, "\n");
    }
  }
}





// issues/179: the formal `av` is an SSU rename of, if it is one. SSU renames
// a variable at a branch it is live across (a phy or phi), and the new Var
// keeps the variable's Sym: it is the same program variable, under a new
// name. A demand on the rename is a demand on the formal. `list.__getitem__`
// is the case: its bounds check is an `if`, `self` is read after it, and
// stage 5's imprecision landed on the renamed `self`, which split_ess_for_type
// skipped as a non-formal rvalue, so nothing split. This is identity, not
// the writer walk below (ifa/157 measured that one dead).
static AVar *ssu_rename_of_formal(AVar *av) {
  if (!av || !av->contour_is_entry_set || !av->var || av->var->is_formal || !av->var->sym) return nullptr;
  EntrySet *es = (EntrySet *)av->contour;
  if (!es || !es->fun) return nullptr;
  for (MPosition *pp : es->fun->positional_arg_positions) {
    AVar *f = es->args.get(pp);
    if (f && f->var && f->var->is_formal && f->var->sym == av->var->sym && !f->is_lvalue) return f;
  }
  return nullptr;
}

static AVar *backtrack_to_own_formal(AVar *av) {
  EntrySet *es = av->contour_is_entry_set ? (EntrySet *)av->contour : nullptr;
  Vec<AVar *> seen, work, viacs;
  seen.set_add(av);
  work.add(av);
  for (int i = 0; i < work.n && i < 4000; i++)
    for (AVar *x : work.v[i]->backward) if (x) {
      if (!seen.set_add(x)) continue;
      if (x->contour != av->contour) {
        // ifa/157, corrected: a value READ OUT OF A CONTAINER does not flow
        // from the formal that carries the container -- it flows from the
        // container's SLOT, which lives in the CreationSet contour. The first
        // version of this walk skipped those and so reported 1.3%
        // reachability, which measured the dataflow shape, not the demand.
        //
        // `tuple.__getitem__` is the case: its result's writers are the slot
        // AVars of fourteen tuple CreationSets, and `self` is the formal whose
        // type holds all fourteen. Link the slot back to that formal.
        if (!x->contour_is_entry_set) viacs.set_add(x);
        continue;
      }
      if (x->var && x->var->is_formal && !x->is_lvalue) return x;
      work.add(x);
    }
  if (!es || !es->fun) return nullptr;
  for (AVar *x : viacs) if (x) {
    CreationSet *xcs = (CreationSet *)x->contour;
    if (!xcs) continue;
    for (MPosition *pp : es->fun->positional_arg_positions) {
      AVar *f = es->args.get(pp);
      if (!f || !f->out || !f->out->type) continue;
      if (f->var && f->var->is_formal && f->out->type->sorted.set_in(xcs)) return f;
    }
  }
  return nullptr;
}

[[nodiscard]] static int split_ess_for_type(Vec<AVar *> &imprecisions, int fdynamic) {
  int analyze_again = 0;
  // Issue 033 M2b: for the plain (non-dynamic) stage-1 path, DECIDE
  // every confluence's split against the same unmutated, converged
  // state, then APPLY. The old shape decided each confluence against
  // a graph already mutated by the previous confluences' splits —
  // deterministic post-035, but order-dependent by construction (the
  // 009/021 family). One semantic change, deliberate: when two
  // confluences target the SAME EntrySet (different positions), the
  // old shape split it twice in one pass — the second split
  // partitioning edges that had been rerouted THIS pass and never
  // re-flowed (exactly the unflowed-contour hazard from the M2a
  // post-mortem, in miniature). Now the first decision per ES wins
  // and later ones are deferred: if the imprecision survives the
  // re-flow, the next pass re-collects it and decides it against
  // settled types. The dynamic path (stage 5's refinable violations)
  // keeps the legacy per-AVar shape — split_edges mutates the graph
  // as it goes, so batched deciding would read its own stage's
  // mutations, the exact thing M2b exists to prevent.
  Vec<ESSplitDecision *> decisions;
  for (AVar *av : imprecisions) {
    ++census.tc_seen;
    if (!av->contour_is_entry_set && getenv("IFA_DBG_TCDROP")) {
      CreationSet *ccs = (CreationSet *)av->contour;
      fprintf(stderr, "[tcdrop] p=%d confluence on CS cs=%d sym=%s defs=%d type=", analysis_pass,
              ccs ? ccs->id : -1, (ccs && ccs->sym && ccs->sym->name) ? ccs->sym->name : "?",
              ccs ? ccs->defs.set_count() : -1);
      if (av->out && av->out->type)
        for (CreationSet *c : av->out->type->sorted)
          if (c && c->sym) fprintf(stderr, " %s", c->sym->name ? c->sym->name : "?");
      fprintf(stderr, "\n");
    }
    if (av->contour_is_entry_set) {
      AVar *target = nullptr;
      if (!av->is_lvalue) {
        if (av->var->is_formal)
          target = av;
        else if (AVar *f = ssu_rename_of_formal(av))
          target = f;
        else {
          ++census.tc_skip_rval, log(LOG_SPLITTING, "[stage1] av %d ES/non-formal-rval skipped\n", av->id);
          if (getenv("IFA_DBG_RETCONF")) classify_rval_confluence(av);  // ifa/157
          // ifa/157: PYC_RETDEMAND backtracked an unresolved dispatch here to
          // an actuator (a formal, or a CreationSet for route 4). The dispatch
          // is transient (sudoku4: 143 on pass 1, 0 from pass 15), its
          // CreationSets went into the confluence-only set route 4 declines,
          // and it changed no corpus verdict
          // (check__PYC_RETDEMAND_1__e5e16b23+83753197). Deleted (ifa/146).
          // ifa/157 steps 1-2 PROBE (IFA_DBG_ESDEMAND) -- NOT a lever. Both
          // were built as PYC_ESDEMAND=1/2 and the stop condition fired.
          //
          // Step 1 was: do not drop an irrepresentable ES-contoured rvalue at
          // `census.tc_skip_rval`; backtrack it through writers INSIDE its own contour
          // to the formal it derives from, and split the contour on that
          // formal. The demand is an irrepresentable CONVERGED type and nothing
          // weaker ("this formal's type is a union" is the fact that made
          // PYC_CPA arbitrary).
          //
          // It does not reach:
          //
          //   program      demanded  ->formal  no formal (contour HAD formals)
          //   sudoku5          3317        43       3274   (3268)
          //   sudoku4          1005        48        957    (919)
          //   softrender       8003        69       7934   (7934, 100%)
          //
          // ~99% of ES-side demands do not derive from any formal of their own
          // contour, and it is not because the contour lacks formals -- on
          // softrender every single failure is in a contour that has them. The
          // value comes from OUTSIDE: a CreationSet member/element read, or a
          // callee return, which the walk stops at by design.
          //
          // Step 2 confirmed the other half. For the 43 that do reach a formal,
          // the formal holds the union on EVERY in-edge, so
          // `decide_entry_set_split` sees `etype == stype` and declines (29
          // nominations, `dec` unchanged at 1, `split(formal)` 0 -- ifa/146's
          // self-blinding). Routing them to `split_edges` instead, which
          // partitions by CreationSet membership bounded to two groups, fires 3
          // times on `sudoku5` and changes nothing.
          //
          // So the EntrySet is the wrong rung for this demand. It lives at
          // CreationSet content -- which agrees with this issue's first
          // measurement (99 of 102 dispatch demands landed on a CreationSet)
          // and with `sudoku5`'s 56 polluted contours, 55 of them `defs=1`.
          if (getenv("IFA_DBG_ESDEMAND") && av->out) {
            if (atype_irrepresentable(av->out->type)) {
              ++census.ed_seen;
              if (backtrack_to_own_formal(av)) {
                ++census.ed_formal;
                // ifa/157 step 2, MEASURED DEAD. Routing the nominated
                // formal to `split_edges` -- partition by the formal's
                // CreationSet membership, bounded to two groups by ifa/146 E --
                // drives `sudoku5` NON-CONVERGENT: "FA flow analysis made no
                // EntrySet progress for 120s". Adding stage 1's own
                // one-split-per-contour-per-pass rule does not help, so it is
                // not volume. Peeling a 14-way receiver union two groups at a
                // time never discharges the demand: the remaining 13-way union
                // is still irrepresentable, so it re-fires every pass forever.
                //
                // The union has to not FORM. See the issue: shedskin gives
                // homogeneous and heterogeneous tuples different TYPES, so the
                // receiver that holds both cannot exist there.
              } else {
                ++census.ed_no_formal;
                EntrySet *aes = (EntrySet *)av->contour;
                if (aes->fun && aes->fun->positional_arg_positions.n > 1) ++census.ed_had_formals;
              }
            } else
              ++census.ed_not_demanded;
          }
        }
      } else {
        AVar *aav = unique_AVar(av->var, av->contour);
        if (is_return_value(aav))
          target = aav;
        else
          ++census.tc_skip_lval, log(LOG_SPLITTING, "[stage1] av %d ES/lval-non-return skipped\n", av->id);
      }
      if (!target) continue;
      if (fdynamic) {
        int r = split_entry_set(target, SPLIT_TYPE, SPLIT_VALUE, fdynamic);
        log(LOG_SPLITTING, "[stage1] av %d ES/%s split_entry_set -> %d\n", av->id, av->is_lvalue ? "return" : "formal",
            r);
        analyze_again |= r;
      } else {
        ESSplitDecision *dec = decide_entry_set_split(target, SPLIT_TYPE, SPLIT_VALUE);
        log(LOG_SPLITTING, "[stage1] av %d ES/%s decide -> %d groups\n", av->id, av->is_lvalue ? "return" : "formal",
            dec ? dec->groups.n : 0);
        if (dec) ++census.tc_dec, decisions.add(dec);
      }
    } else {
      ++census.tc_skip_cs;
      // ifa/133: hand it to the pass's last rung rather than dropping it.
      // `av->contour` is the CreationSet whose element (or positional var)
      // holds the irreconcilable union; its creation points are `defs`.
      // The branch guarantees a CreationSet contour; liveness
      // (`fa->css_set`) is re-checked at the point of use, as split_css does.
      if (CreationSet *ccs = (CreationSet *)av->contour) tc_cs_dropped.set_add(ccs);
      log(LOG_SPLITTING, "[stage1] av %d CS-contour deferred to CS_DEF_PARTITION\n", av->id);
    }
  }
  Vec<EntrySet *> applied;
  for (ESSplitDecision *dec : decisions) {
    if (applied.set_in(dec->es)) {
      ++census.tc_defer;
      log(LOG_SPLITTING, "[stage1] av %d es %d DEFERRED: es already split this pass (next pass re-decides)\n",
          dec->av->id, dec->es->id);
      continue;
    }
    // Claim the ES whether or not the apply reports a split: the
    // apply may mutate (detach/re-park edges) even when nothing
    // ends up counted, and a second decision must never run against
    // a possibly-touched ES.
    applied.set_add(dec->es);
    int r = apply_entry_set_split(dec);
    if (const char *dn = getenv("IFA_DBG_DECIDE"))
      if (dec->es->fun && dec->es->fun->sym && dec->es->fun->sym->name && !strcmp(dec->es->fun->sym->name, dn))
        fprintf(stderr, "APPLY p=%d es=%d av=%d -> %d\n", analysis_pass, dec->es->id, dec->av->id, r);
    log(LOG_SPLITTING, "[stage1] av %d es %d apply -> %d\n", dec->av->id, dec->es->id, r);
    if (r) (dec->av->is_lvalue ? census.tc_return : census.tc_formal)++;
    analyze_again |= r;
  }
  return analyze_again;
}



static bool back_reaching(AVar *av, Vec<AVar *> &reached) {
  if (reached.set_in(av)) return true;
  Accum<AVar *> seen;
  seen.add(av);
  // Index-based: elements appended during iteration must be
  // visited (full backward closure), and a range-for would hold
  // pointers into a Vec that add() can reallocate. Survey B3.
  for (int i = 0; i < seen.asvec.n; i++) {
    AVar *x = seen.asvec.v[i];
    for (AVar *r : x->backward) if (r) {
      if (reached.set_in(r)) return true;
      seen.add(r);
    }
  }
  return false;
}

static void all_back_reaching(Vec<AVar *> &dispatched, Vec<AVar *> &reached, Vec<AVar *> &result) {
  for (AVar *av : dispatched) if (back_reaching(av, reached)) result.set_add(av);
}

static bool is_call_result(AVar *av) {
  PNode *p = av->var->def;
  if (p && av->contour_is_entry_set) {
    EntrySet *es = (EntrySet *)av->contour;
    return es->out_edge_map.get(p) != nullptr;
  }
  return false;
}

static bool result_is_different(AVar *result, AEdge *e) {
  for (int i = 0; i < e->pnode->lvals.n; i++)
    if (result == e->rets[i]) return e->to->rets[i]->out->type != result->out->type;
  assert(!"found");
  return false;
}



// pyc issues/225: does formal `f` FORM the union `want` (several of its
// sources bring parts of it, none brings all)?
static bool formal_forms_union(AVar *f, Vec<CreationSet *> &want) {
  if (want.n < 2) return false;
  int sources = 0;
  for (AVar *b : f->backward) {
    if (!b || !b->out) continue;
    bool all = true, some = false;
    for (CreationSet *c : want) { if (b->out->in(c)) some = true; else all = false; }
    if (all) return false;
    if (some) sources++;
  }
  return sources > 1;
}

// pyc issues/225: walk a union of CLASSES held by `start` back to the first
// formal where it forms, and partition that function by class there.
static bool backtrack_class_union(AVar *start, Vec<AVar *> &imprecisions, int vid) {
  if (!start || !start->out) return false;
  Vec<CreationSet *> classes;
  for (CreationSet *c : start->out->sorted)
    if (c && c->sym && c->sym->type_kind == Type_RECORD && !c->sym->num_kind && c->sym != sym_nil_type) classes.add(c);
  if (classes.n < 2) return false;
  Vec<AVar *> seen, work;
  seen.set_add(start);
  work.add(start);
  for (int i = 0; i < work.n && i < 4000; i++) {
    AVar *a = work.v[i];
    if (a != start && a->var && a->var->is_formal && a->contour_is_entry_set && a->out) {
      Vec<CreationSet *> want;
      for (CreationSet *c : a->out->sorted)
        if (c && classes.in(c)) want.add(c);
      if (formal_forms_union(a, want)) {
        record_class_partition(a);
        imprecisions.set_add(a);
        if (getenv("IFA_DBG_VIOL"))
          fprintf(stderr, "[viol-classbt] p=%d av=%d -> formal av=%d %s in es=%d %s\n", analysis_pass, vid, a->id,
                  a->var->sym->name ? a->var->sym->name : "?", ((EntrySet *)a->contour)->id,
                  ((EntrySet *)a->contour)->fun->sym->name ? ((EntrySet *)a->contour)->fun->sym->name : "?");
        return true;
      }
    }
    for (AVar *b : a->backward)
      if (b && b->out && b->out->some_intersection(classes) && seen.set_add(b)) work.add(b);
  }
  return false;
}

static void collect_violation_imprecisions(Vec<ATypeViolation *> &violations, Vec<AVar *> &imprecisions) {
  for (ATypeViolation *v : violations) if (v) {
    // ifa/133 probe: why does a violation NOT become a split candidate?
    if (getenv("IFA_DBG_VIOL")) {
      AVar *a = v->av;
      char cbuf[128];
      cchar *in_name = "(cs)";
      if (a->contour_is_entry_set && ((EntrySet *)a->contour)->fun &&
          ((EntrySet *)a->contour)->fun->sym && ((EntrySet *)a->contour)->fun->sym->name)
        in_name = ((EntrySet *)a->contour)->fun->sym->name;
      else if (!a->contour_is_entry_set && a->contour != GLOBAL_CONTOUR && a->contour) {
        CreationSet *acs = (CreationSet *)a->contour;
        snprintf(cbuf, sizeof(cbuf), "cs#%d(%s)", acs->id, (acs->sym && acs->sym->name) ? acs->sym->name : "?");
        in_name = cbuf;
      }
      fprintf(stderr, "[viol] kind=%d av=%d var=%s in=%s type=", (int)v->kind, a->id,
              (a->var && a->var->sym && a->var->sym->name) ? a->var->sym->name : "(anon)", in_name);
      if (a->out && a->out->type)
        for (CreationSet *c : a->out->type->sorted) if (c && c->sym)
          fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
      fprintf(stderr, " | container=%s", a->container ? "yes" : "NULL");
      if (a->container)
        fprintf(stderr, " container_out_n=%d container_var=%s", a->container->out ? a->container->out->n : -1,
                (a->container->var && a->container->var->sym && a->container->var->sym->name)
                    ? a->container->var->sym->name : "(anon)");
      fprintf(stderr, " is_call_result=%d\n", is_call_result(a) ? 1 : 0);
    }
    if (v->av->container && v->av->container->out->n > 1) {
      imprecisions.set_add(v->av->container);
      backtrack_class_union(v->av->container, imprecisions, v->av->id);  // pyc issues/225
    }
    // ifa/174: BACKTRACK TO THE LOAD THAT MADE THE UNION. The test above
    // asks only whether the violating AVar is itself a load over a union
    // receiver. The union is usually made upstream and carried here:
    // richards' `Task.runTask` does `self.fn(msg, self.handle)` with `self`
    // any of four Task classes, each holding its own TaskRec -- so the load
    // `self.handle` is the union of four records, it becomes
    // `HandlerTask.fn`'s formal `r`, then `h`, then the self captured by
    // `h.workInAdd`'s bound-method closure, which is where the dispatch
    // fails and the violation lands (on a CS-contoured AVar that stage 5
    // cannot use). Walk back along the value flow while it still carries a
    // union, and hand the receiver of the first union-receiver LOAD to the
    // type splitter. That splits `runTask` by the class of `self` --
    // shedskin's analysis does the same and then emits one C++ method with
    // a cast (`HandlerTaskRec *r = (HandlerTaskRec *)__r`).
    else if (loadbt_enabled()) {
      Vec<AVar *> seen, work;
      seen.set_add(v->av);
      work.add(v->av);
      // The write backtrack is for a union of CLASSES (an object of one
      // class carrying another's record). A union of numbers is not one
      // (softrender's int/float residue, ifa/156): splitting its writers
      // by class removes the numeric coercion it is permitted.
      int nrec = 0;
      if (v->av->out && v->av->out->type)
        for (CreationSet *c : v->av->out->type->sorted)
          if (c && c->sym && c->sym->type_kind == Type_RECORD && !c->sym->num_kind) ++nrec;
      bool records_union = nrec >= 2;
      for (int i = 0; i < work.n && i < 2000; i++) {
        AVar *a = work.v[i];
        if (getenv("IFA_DBG_LOADBT"))
          fprintf(stderr, "  [loadbt-walk] p=%d av=%d var=%s es=%d prim=%d container=%d(n=%d) back=%d\n", analysis_pass,
                  a->id, a->var && a->var->sym && a->var->sym->name ? a->var->sym->name : "-",
                  a->contour_is_entry_set ? ((EntrySet *)a->contour)->id : -1,
                  a->var && a->var->def && a->var->def->prim ? a->var->def->prim->index : -1,
                  a->container ? a->container->id : -1, a->container && a->container->out ? a->container->out->n : -1,
                  a->backward.n);
        // pyc issues/225: or the WRITE that put a union of classes into a field. A
        // load whose receiver is already one class can still read a union,
        // when one writer contour (`Task.__init__`'s `self.handle = r`) is
        // shared by several classes and stores each one's own record into
        // all of them. The store's value temporary (a tval, which has no
        // defining node) has the written object as its container, so the
        // same step splits the writer by the class of the object it writes.
        if (a != v->av && a->container && a->container->contour_is_entry_set && a->container->out &&
            a->container->out->n > 1 && a->var &&
            ((!a->var->def && records_union) || (a->var->def && a->var->def->prim && a->var->def->prim->index == P_prim_period))) {
          // The load's receiver is the in-body (SSU-renamed) `self`; the
          // type splitter acts on the FORMAL it flows from, in the same
          // contour.
          AVar *recv = a->container;
          {
            Vec<AVar *> s2, w2;
            s2.set_add(recv);
            w2.add(recv);
            for (int j = 0; j < w2.n && j < 200; j++) {
              AVar *r = w2.v[j];
              if (r->var && r->var->is_formal) { recv = r; break; }
              for (AVar *b : r->backward)
                if (b && b->contour == a->contour && s2.set_add(b)) w2.add(b);
            }
          }
          imprecisions.set_add(recv);
          if (getenv("IFA_DBG_VIOL"))
            fprintf(stderr, "[viol-loadbt] av=%d -> receiver av=%d of load av=%d in es=%d\n", v->av->id,
                    a->container->id, a->id, ((EntrySet *)a->contour)->id);
          break;
        }
        // pyc issues/225: or a FORMAL that holds the union: one contour shared
        // by callers that each bring one class (enum's `__pyc_enum_add__(cls,
        // m)`, for every enum class) returns the union to all of them. That
        // contour is the confluence; split it by this formal.
        // Only where the union FORMS: if one caller already brings all of it,
        // the merge is upstream of that caller and the walk goes on.
        auto forms_union = [&](AVar *f) {
          Vec<CreationSet *> want;
          for (CreationSet *c : f->out->sorted)
            if (c && v->av->out->type->sorted.in(c)) want.add(c);
          if (want.n < 2) return false;
          int sources = 0;
          for (AVar *b : f->backward) {
            if (!b || !b->out) continue;
            bool all = true, some = false;
            for (CreationSet *c : want) { if (b->out->in(c)) some = true; else all = false; }
            if (all) return false;
            if (some) sources++;
          }
          return sources > 1;
        };
        if (a != v->av && a->var && a->var->is_formal && a->contour_is_entry_set && a->out && a->out->n > 1 &&
            v->av->out && v->av->out->type && forms_union(a)) {
          imprecisions.set_add(a);
          if (getenv("IFA_DBG_VIOL"))
            fprintf(stderr, "[viol-formalbt] av=%d -> formal av=%d in es=%d\n", v->av->id, a->id,
                    ((EntrySet *)a->contour)->id);
          break;
        }
        // pyc issues/225: or a CALL dispatched on a union of classes whose
        // targets return different parts of the offending union. ctypes'
        // `pointer(x)` is `x.__pyc_ffi_pointer__()`, with `x` any Structure:
        // each class returns its own pointer class, so the stage-0 hoist's
        // merged `x` hands `{P_Point, P_TM}` to a foreign call that takes one.
        // No field is loaded and no formal forms THIS union; the confluence
        // is the receiver, which forms the union of classes it dispatched on.
        if (a->contour_is_entry_set && a->var && a->var->def && v->av->out && v->av->out->type) {
          EntrySet *aes = (EntrySet *)a->contour;
          PNode *call = a->var->def;
          Vec<AEdge *> *edges = aes->out_edge_map.get(call);
          int parts = 0;
          AType *first = nullptr;
          bool differ = false;
          if (edges)
            for (AEdge *e : *edges) {
              if (!e || !e->to || !e->fun || !e->fun->rets.n || !aes->out_edges.set_in(e)) continue;
              AVar *r = make_AVar(e->fun->rets[0], e->to);
              AType *t = r->out ? r->out->type : nullptr;
              if (!t || !t->some_intersection(v->av->out->type->sorted)) continue;
              parts++;
              if (!first) first = t;
              else if (t != first) differ = true;
            }
          if (parts > 1 && differ) {
            Vec<AVar *> objs;
            if (call->rvals.n >= 2) objs.add(make_AVar(call->rvals[1], aes));
            AVar *callee = call->rvals.n ? make_AVar(call->rvals[0], aes) : nullptr;
            {
              Vec<AVar *> bound;  // ifa/221: a bound-site marker's receivers too
              bound_receivers(callee, aes, bound);
              for (AVar *bv : bound) objs.set_add(bv);
            }
            bool acted = false;
            for (AVar *o : objs)
              if (o && o->out && backtrack_class_union(o, imprecisions, v->av->id)) acted = true;
            if (acted) {
              if (getenv("IFA_DBG_VIOL"))
                fprintf(stderr, "[viol-callbt] av=%d -> call result av=%d in es=%d\n", v->av->id, a->id, aes->id);
              break;
            }
          }
        }
        // Follow every writer that CONTRIBUTES to the offending union, not
        // only writers that are unions themselves: a join of narrowed arms
        // (`assert isinstance(h, ARec)` rejoining its failing arm) has
        // single-typed inputs whose sources upstream are the union again.
        for (AVar *b : a->backward)
          if (b && b->out && b->out->type && v->av->out && v->av->out->type &&
              b->out->type->some_intersection(v->av->out->type->sorted) && seen.set_add(b))
            work.add(b);
      }
    }
    // ifa/133: PYC_VIOLCS (hand a CS-contoured violation to route 4; mode 2
    // also every CreationSet on its backward closure, mode 3 the same from
    // route 4) fixed no program: mode 1 inert, mode 3 +1038 CreationSets
    // (sweeps check__PYC_VIOLCS_{1,2,3}__e254f017+dcb2b1b0); deleted by
    // ifa/146.

    // ifa/146 E: PYC_ESRECV (a violation inside a contour makes its RECEIVER
    // an imprecision, and a BOXING -- mode 2 also an argument -- violation
    // splits the contour by which refused basics each caller brings) fixed
    // no program and broke fysphun (sweeps
    // check__PYC_ESRECV_{1,2}__e254f017+dcb2b1b0); deleted.

    // issues/219: A DEMAND FOR A CONSTANT NAME. `getattr(o, name)` needs
    // `name` to be one string in each contour (to_symbol). It is a str the
    // analysis does not know when it is derived from a value that is a
    // union in this contour -- shedskin's visitor builds it from
    // `node.__class__.__name__`, with `node` any AST class. The derivation
    // (class_name, strcat, typeof) connects each operand to its result
    // through a temporary that carries no values, so walk back along every
    // flow in the contour and hand each FORMAL that holds a union to the
    // type splitter: splitting by it makes every derivation one constant.
    // The demand alone decides whether to split; the walk only names which
    // formals.
    if (v->send && v->send->var && v->send->var->def && v->send->var->def->prim &&
        v->send->var->def->prim->index == P_prim_to_symbol && v->av->contour_is_entry_set) {
      // The walk follows the derivation into a callee (`"visit_" + n` is
      // computed in str.__add__'s contour) and back out only to the call
      // site it came from: from a formal it steps only into contours already
      // on its path, never to the callee's other callers. A formal holding a
      // union is a confluence: collected, and not walked past.
      const bool dbg = getenv("IFA_DBG_NAMEBT") != nullptr;
      Vec<void *> path;
      Vec<AVar *> seen, work;
      path.set_add(v->av->contour);
      seen.set_add(v->av);
      work.add(v->av);
      for (int i = 0; i < work.n && i < 4000; i++) {
        AVar *a = work.v[i];
        bool formal = a->var && a->var->is_formal;
        if (formal && a->out && a->out->n > 1) {
          imprecisions.set_add(a);
          record_class_partition(a);  // pyc issues/225
          if (dbg)
            fprintf(stderr, "[namebt] av=%d -> formal av=%d %s (%d types) in es=%d\n", v->av->id, a->id,
                    a->var->sym->name ? a->var->sym->name : "?", a->out->n, ((EntrySet *)a->contour)->id);
          continue;
        }
        if (dbg && getenv("IFA_DBG_NAMEBT")[0] == '2') {
          fprintf(stderr, "   walk %d av=%d var=%s formal=%d n=%d es=%d fun=%s back:", v->av->id, a->id,
                  a->var && a->var->sym && a->var->sym->name ? a->var->sym->name : "-", formal, a->out ? a->out->n : -1,
                  a->contour_is_entry_set ? ((EntrySet *)a->contour)->id : -1,
                  a->contour_is_entry_set && ((EntrySet *)a->contour)->fun ? ((EntrySet *)a->contour)->fun->sym->name : "-");
          for (AVar *b : a->backward) if (b) fprintf(stderr, " %d%s", b->id, path.set_in(b->contour) ? "" : "x");
          fprintf(stderr, "\n");
        }
        for (AVar *b : a->backward) {
          if (!b || seen.set_in(b)) continue;
          if (!path.set_in(b->contour)) {
            // Only a CALL RESULT leads into a new contour (the callee's); any
            // other flow out of the path is to another caller.
            if (formal || !is_call_result(a) || !b->contour_is_entry_set || b->contour == GLOBAL_CONTOUR) continue;
            path.set_add(b->contour);
          }
          seen.set_add(b);
          work.add(b);
        }
      }
    }
    if (is_call_result(v->av)) {
      Vec<AVar *> dispatched;
      PNode *p = v->av->var->def;
      EntrySet *es = (EntrySet *)v->av->contour;
      Vec<AEdge *> *ve = es->out_edge_map.get(p);
      if (ve) {
        for (AEdge *e : *ve) if (e && es->out_edges.set_in(e)) {
          if (result_is_different(v->av, e)) {
            form_MPositionAVar(x, e->args) {
              if (e->to->filters.get(x->key)) dispatched.set_add(x->value);
              if (e->match->formal_filters.get(x->key) != x->value->out) dispatched.set_add(x->value);
            }
          }
        }
      }
      Vec<AVar *> args;
      form_MPositionAVar(x, es->args) args.set_add(x->value);
      all_back_reaching(dispatched, args, imprecisions);
    }
  }
  imprecisions.set_to_vec();
  // Issue 033 D7: canonicalize before split_ess_for_type /
  // split_with_type_marks iterate this in a first-wins-short-circuit
  // loop (split_entry_set returns early once es->split is set) --
  // without a stable order, which AVar "drives" a given ES's split
  // this pass depends on open-addressed hash-bucket layout.
  qsort_by_id(imprecisions);
}

// ifa/196: When an active edge `e` targets a filtered EntrySet (`e->to->filters`)
// and a positional actual grows to include a CreationSet accepted by
// `e->match->formal_filters` but excluded by `e->to->filters` (and uncovered by
// any other active edge at the same call site), spawn a sibling edge covering
// the uncovered types so valid CreationSets are not misreported as
// `illegal call argument type`.
[[nodiscard]] static int repair_filtered_edge_coverage() {
  int repaired = 0;
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_send_PNodes) {
      if (p->prim) continue;
      Vec<EntrySet *> ess;
      f->ess.set_intersection(fa->ess_set, ess);
      for (EntrySet *from : ess) {
        if (!from || !from->live_pnodes.set_in(p)) continue;
        Vec<AEdge *> *m = from->out_edge_map.get(p);
        if (!dispatched_this_pass(from, m)) continue;
        bool has_filtered = false;
        for (AEdge *e : *m)
          if (e && from->out_edges.set_in(e) && e->to && e->to->filters.n) { has_filtered = true; break; }
        if (!has_filtered) continue;
        Vec<AVar *> actuals;
        for (AEdge *me : *m) {
          if (!me || !from->out_edges.set_in(me)) continue;
          form_MPositionAVar(x, me->args) if (x->key->is_positional()) actuals.set_add(x->value);
        }
        for (AVar *av : actuals) {
          if (!av || !av->out) continue;
          Vec<AType *> filters;
          for (AEdge *e : *m) {
            if (!e || !from->out_edges.set_in(e)) continue;
            form_MPositionAVar(x, e->args) {
              if (x->value != av || !x->key->is_positional()) continue;
              AVar *filtered = e->filtered_args.get(x->key);
              if (filtered) filters.add(filtered->out);
            }
          }
          AType *t = type_diff_all(av->out, filters);
          if (empty_type_minus_partial_applications(t)) continue;
          t = type_minus_partial_applications(t);
          // Snapshot active edges before copy_AEdge mutates *m.
          Vec<AEdge *> snap;
          for (AEdge *e : *m) if (e && from->out_edges.set_in(e)) snap.add(e);
          for (AEdge *e : snap) {
            if (!e->to || !e->to->filters.n) continue;
            bool spawned = false;
            form_MPositionAVar(x, e->args) {
              if (x->value != av || !x->key->is_positional()) continue;
              MPosition *pos = x->key;
              AType *cur_f = e->to->filters.get(pos);
              if (!cur_f) continue;
              AType *formal_f = e->match->formal_filters.get(pos);
              if (!formal_f) continue;
              AType *uncovered = type_intersection(t, formal_f);
              if (!uncovered || uncovered == fa->type_world.bottom_type) continue;
              // If every uncovered CS is an untagged sym already present in cur_f,
              // spawning a second contour at this call site creates an
              // undispatchable untagged call (mastermind2). Widen cur_f instead:
              // compatible CSs share one contour; incompatible ones surface a
              // demand in that contour and split upstream.
              bool same_untagged = true;
              for (CreationSet *uc : uncovered->sorted) {
                if (!uc || !uc->sym || uc->sym->type_kind == Type_RECORD) { same_untagged = false; break; }
                bool in_cur = false;
                for (CreationSet *cc : cur_f->sorted) if (cc && cc->sym == uc->sym) { in_cur = true; break; }
                if (!in_cur) { same_untagged = false; break; }
              }
              if (same_untagged) {
                e->to->filters.put(pos, type_union(cur_f, uncovered));
                repaired = 1;
                spawned = true;
                break;
              }
              // pyc issues/225: under a class partition, each uncovered
              // CreationSet goes to its class's contour, never to one new
              // contour holding all of them.
              if (class_partition_at(e->to->fun, pos)) {
                for (CreationSet *uc : uncovered->sorted) {
                  if (!uc || !uc->sym) continue;
                  EntrySet *home = class_home(e->to->fun, pos, uc, e, nullptr, nullptr);
                  bool have = false;
                  for (AEdge *oe : *m)
                    if (oe && oe->to == home && oe->match == e->match) { have = true; break; }
                  if (!have) {
                    copy_AEdge(e, home);
                    repaired = 1;  // only a new edge is a repair; one in place is not
                  }
                }
                spawned = true;
                break;
              }
              // pyc issues/226: the contour is one part of a per-receiver
              // partition (its filter names one CreationSet of this class), so
              // the demand already asked for these apart. A newcomer of the
              // class gets its own part, as the partition would have given it;
              // one contour for all of them is the "rest" contour whose fresh
              // copies carry their union (see split_edges_one_step).
              {
                CreationSet *one = nullptr;
                bool per_cs = true;
                for (CreationSet *cc : cur_f->sorted) {
                  if (!cc || !cc->sym || cc->sym->type == sym_nil_type) continue;
                  if (one) { per_cs = false; break; }
                  one = cc;
                }
                for (CreationSet *uc : uncovered->sorted)
                  if (!uc || !one || uc->sym != one->sym) { per_cs = false; break; }
                if (per_cs && one) {
                  for (CreationSet *uc : uncovered->sorted) {
                    Map<MPosition *, AType *> of;
                    of.copy(e->to->filters);
                    of.put(pos, make_AType(uc));
                    EntrySet *home = nullptr;
                    for (EntrySet *cand : e->to->fun->ess)
                      if (cand && cand->filters.get(pos) && !cand->filters.some_disjunction(of)) { home = cand; break; }
                    if (!home) {
                      home = new EntrySet(e->to->fun);
                      e->to->fun->ess.add(home);
                      home->filters.copy(of);
                      home->split = e->to;
                    }
                    bool have = false;
                    for (AEdge *oe : *m)
                      if (oe && oe->to == home && oe->match == e->match) { have = true; break; }
                    if (have) continue;
                    copy_AEdge(e, home);
                    repaired = 1;
                  }
                  spawned = true;
                  break;
                }
              }
              Map<MPosition *, AType *> nf;
              nf.copy(e->to->filters);
              nf.put(pos, uncovered);
              EntrySet *tes = nullptr;
              for (EntrySet *cand : e->to->fun->ess)
                if (cand && cand->filters.get(pos) && !cand->filters.some_disjunction(nf)) { tes = cand; break; }
              if (!tes) {
                tes = new EntrySet(e->to->fun);
                e->to->fun->ess.add(tes);
                tes->filters.copy(nf);
                tes->split = e->to;
              }
              bool dup = false;
              for (AEdge *oe : *m)
                if (oe && oe->to == tes && oe->match == e->match) { dup = true; break; }
              if (dup) continue;
              copy_AEdge(e, tes);
              repaired = 1;
              spawned = true;
              break;
            }
            if (spawned) break;
          }
        }
      }
    }
  }
  return repaired;
}

[[nodiscard]] static int split_for_violations(Vec<ATypeViolation *> &violations) {
  Vec<AVar *> imprecisions;
  collect_violation_imprecisions(violations, imprecisions);
  log(LOG_SPLITTING, "[stage5] %d violations -> %d imprecisions\n", violations.n, imprecisions.n);
  // Issue 033 D6: a Var whose violation already drove two full
  // stage-5 split attempts and still violates is not refinable by
  // contour splitting (e.g. fysphun's numeric-coercion residue) —
  // exclude it instead of manufacturing contours every pass. The
  // count is per-Var (stable identity) and persistent, so a
  // violation that a split DID resolve never reaches the cutoff.
  Vec<AVar *> refinable;
  // ifa/146: count only FUTILE attempts. An attempt that narrowed the
  // violating value since the last one (fewer CreationSets in its type) is
  // progress, and resets the count. The count was raw, which made the cap a
  // refusal on a NUMBER of attempts: stage 5's two-group split
  // (`split_edges`) separates richards' four Task receivers in three
  // attempts (4 -> 1+3 -> 1+2 -> 1+1), and the cap of 2 stopped it one
  // short, so `h.workInAdd(pkt)` saw IdleTaskRec and the program was
  // refused. What the cap is FOR is the violation no split can narrow:
  // softrender's int/float rows (a genuine merge, ifa/156) re-split every
  // pass to the pass limit without it, at {int64, float64} each time.
  static Map<Var *, int> last_span;
  for (AVar *av : imprecisions) {
    int span = av->out && av->out->type ? av->out->type->sorted.n : 0;
    int prev = last_span.get(av->var);
    last_span.put(av->var, span);
    if (prev && span < prev) fa->violation_split_attempts.put(av->var, 0);
    int attempts = fa->violation_split_attempts.get(av->var);
    // ifa/133: PYC_VIOLATTEMPTS caps stage-5 attempts per Var; 0 = no cap.
    // Default stays 2 (issue 033 D6) until this is measured.
    static int violattempts = -1;
    if (violattempts < 0) {
      cchar *vv = getenv("PYC_VIOLATTEMPTS");
      violattempts = vv ? atoi(vv) : 2;
    }
    if (violattempts && attempts >= violattempts) {
      log(LOG_SPLITTING, "[nonrefinable] var %d %s: %d stage-5 split attempts, excluding\n", av->var->sym->id,
          av->var->sym->name ? av->var->sym->name : "", attempts);
      continue;
    }
    fa->violation_split_attempts.put(av->var, attempts + 1);
    log(LOG_SPLITTING, "[stage5-attempt] var %d %s attempt %d (av %d)\n", av->var->sym->id,
        av->var->sym->name ? av->var->sym->name : "", attempts + 1, av->id);
    refinable.add(av);
  }
  if (getenv("IFA_DBG_STAGE5DETAIL"))
    for (AVar *av : refinable)
      fprintf(stderr, "[stage5in] p=%d av=%d var=%s in=%s es=%d lvalue=%d formal=%d spans=%d\n", analysis_pass,
              av->id, (av->var && av->var->sym && av->var->sym->name) ? av->var->sym->name : "(anon)",
              (av->contour_is_entry_set && ((EntrySet *)av->contour)->fun && ((EntrySet *)av->contour)->fun->sym &&
               ((EntrySet *)av->contour)->fun->sym->name)
                  ? ((EntrySet *)av->contour)->fun->sym->name : "(cs)",
              av->contour_is_entry_set ? ((EntrySet *)av->contour)->id : -1, av->is_lvalue ? 1 : 0,
              (av->var && av->var->is_formal) ? 1 : 0,
              (av->out && av->out->type) ? av->out->type->sorted.n : -1);
  int analyze_again = split_ess_for_type(refinable, SPLIT_DYNAMIC);
  // ifa/146 D, second pass: `split_with_type_marks` used to run here as the
  // VIOLATION stage's fallback when type splitting found nothing. It was
  // mark-based -- provenance -- and D's first pass missed it because,
  // unlike the other two, it was never gated by `PYC_NOMARK`; deleting that
  // flag did not touch it. Found by auditing which callers still pass
  // `SPLIT_MARK` (ifa/146 F).
  //
  // Measured before removal: pyc suite 313 passed / 0 failed, corpus
  // verdicts identical on all 77 with container CreationSets unchanged at
  // 2736. Like the other two it fired on exactly one program, `plcfrs`,
  // where turning it off REMOVED contours (ess 1094 -> 1088).
  return analyze_again;
}

static void clear_splits() {
  for (EntrySet *es : fa->ess) es->split = 0;
  for (CreationSet *cs : fa->css) cs->split = 0;
  fa_pass_retargeted.clear();  // ifa/issues/111 M1
}

// NOTE deliberately takes no confluence input: the loop's first
// action collects its own CS setter confluences. It used to take
// the caller's type-confluences Vec by reference as scratch --
// collect_cs_setter_confluences clear()s and refills it -- which
// clobbered `confluences` between extend_analysis stages 3 and 4,
// so stage 4's mark seeding always ran over the emptied vector
// and the mark-setter stages could never fire (issue 007/032).

// ifa/issues/045: precision splitting of method contours per
// receiver CreationSet, for classes explicitly marked
// clone_methods_per_cs (pyc: classes whose __init__ params use
// __pyc_clone_constants__). Violation-driven stages never separate
// same-class receiver CSs (no violation arises in the merged method
// itself), but the merge lets one receiver's field WRITES widen
// every sibling CS's fields, destroying per-CS constants callers
// fold on (issue 040's range/__pyc_more__ trace). Runs ONLY when
// every stage above found nothing, and reuses split_edges'
// find_or_make_filtered_entry_set routing, so products are re-FOUND
// (not re-minted) across passes -- the issue 033 stability rule.
// PYC_RECVFAN (ifa/issues/104 option 1) was REMOVED 2026-09-07, on the
// author's directive: IFA is demand splitting, never arbitrary splitting.
//
// It set `mixed_container = true` for ANY receiver whose CreationSets were
// all containers -- its own comment said "deliberately NOT requiring the
// classes to DIFFER" -- and then fanned the EntrySet once per receiver
// CreationSet. There was no demand test anywhere in that path. The
// partition size was the RECEIVER COUNT, which is the same defect this
// file already names for `split_es_by_call_site` mode 1: "a FAN-OUT, not a
// separation -- the partition size is the caller count rather than the
// number of distinct element types". Modes >= 2 additionally lifted the
// cascade gate, so the fan preempted the finer stages that exist to
// make it unnecessary.
//
// Measured on `bh` before removal, and the numbers are the tell: =2 left 1
// warning, =3 left 5 (MORE splitting, WORSE result), and =2 combined with
// a forced route 4 cleared the element union but introduced new
// `unresolved call '__init__'` and `matching function not found` failures.
// Splitting past what demand justifies multiplies contours until dispatch
// can no longer resolve them.
//
// The demand it was groping at is real and still open: a union receiver
// whose SUM has NO element channel reaching a method that needs
// `sizeof_element` (ifa/104's `{list, tuple}`, ifa/109's sunfish
// `tuple | tuple` slice). That is a representation demand and belongs
// behind IFACallbacks as a test on the receiver, not as a fan over
// receivers. Re-adding a fan is not the fix.
//
// Removal is behaviour-preserving: the lever defaulted to 0, so
// `mixed_container` was always false and `per_cs_forced` always 0.

static bool cs_is_per_cs_method_class(CreationSet *cs) {
  if (!cs || !cs->sym) return false;
  if (cs->sym->clone_methods_per_cs) return true;
  Sym *t = cs->sym->type ? unalias_type(cs->sym->type) : 0;
  return t && t->clone_methods_per_cs;
}

[[nodiscard]] static int split_for_per_cs_method_receivers() {
  int analyze_again = 0;
  int n_ess = fa->ess.n;
  for (int i = 0; i < n_ess; i++) {
    EntrySet *es = fa->ess[i];
    // NOTE es->split is LINEAGE (set on every filtered-split
    // product), not "being split away" -- most method ESs are
    // products, so do NOT skip on it. Skip only edge-less ESs
    // (emptied by earlier splits).
    if (!es) continue;
    if (!es->fun || !es->fun->sym) continue;
    bool has_edges = false;
    for (AEdge *ee : es->edges) if (ee) { has_edges = true; break; }
    if (!has_edges) continue;
    // Deterministic arg order (issue 035): positional positions,
    // not args-map bucket order.
    for (MPosition *p : es->fun->positional_arg_positions) {
      AVar *av = es->args.get(p);
      if (!av || !av->out || !av->out->type || av->out->type->sorted.n < 2) continue;
      bool all_flagged = true;
      Sym *cls = 0;
      for (CreationSet *cs : av->out->type->sorted) {
        if (!cs_is_per_cs_method_class(cs)) { all_flagged = false; break; }
        Sym *t = cs->sym->clone_methods_per_cs ? cs->sym : unalias_type(cs->sym->type);
        if (!cls) cls = t;
        else if (cls != t) { all_flagged = false; break; }  // one class per split
      }
      if (!all_flagged) continue;
      if (split_edges(av, 0, 0)) {
        analyze_again = 1;
        log(LOG_SPLITTING, "[per-cs] split es %d fun %s %d at arg %p (%d receiver CSs)\n", es->id,
            es->fun->sym->name ? es->fun->sym->name : "", es->fun->sym->id, (void *)p, av->out->type->sorted.n);
      }
    }
  }
  return analyze_again;
}

// The five split stages (extend_analysis minus its stall/pass-cap
// bookkeeping), extracted so the sticky stall guard in
// extend_analysis can skip them wholesale once the guard has fired.
static void dbg_es_per_fun() {
  if (!getenv("IFA_DBG_ESPERFUN")) return;
  Map<Fun *, int> per;
  for (EntrySet *x : fa->ess) if (x && x->fun) per.put(x->fun, per.get(x->fun) + 1);
  int funs = 0, multi = 0, mx = 0; Fun *worst = nullptr;
  form_Map(MapElemFunPint, e, per) {
    ++funs;
    if (e->value > 1) ++multi;
    if (e->value > mx) { mx = e->value; worst = e->key; }
  }
  if (census.ck_single + census.ck_irrep + census.ck_samesym + census.ck_repr)
    fprintf(stderr, "CONFKIND single=%d IRREPRESENTABLE=%d same_sym=%d representable_union=%d\n", census.ck_single, census.ck_irrep, census.ck_samesym, census.ck_repr);
  if (census.grp_total) fprintf(stderr, "GROUPSPLIT total=%d scattered=%d\n", census.grp_total, census.grp_scattered);
  fprintf(stderr, "ESPERFUN pass=%d ess=%d funs=%d funs_with_multiple=%d max=%d worst=%s\n", analysis_pass,
          fa->ess.n, funs, multi, mx, (worst && worst->sym && worst->sym->name) ? worst->sym->name : "?");
}

// ifa/151: CONST_DEMAND -- split a contour on a constant argument, on demand.
//
// A constant union is a FACT; the DEMAND is something observing it and
// being unable to proceed. Here that is a violation: at this pass's fixed
// point, some operation in contour E cannot proceed. Walk backward from it
// -- through the value it complains about, and through the condition of
// every branch in E the violation is control-dependent on that did not fold
// (a live arm that should be dead is
// the commonest way a merged constant surfaces: `isinstance(x, list)` over
// a merged class argument, `0 < len(()) - 0` over a merged `__sub__`) --
// and, following call results down into their callees, look for a formal
// whose in-edges DISAGREE on a constant. That formal starts keeping
// constants apart (EntrySet::const_positions); TYPE_CONFLUENCE partitions
// it on the next pass exactly as it does an annotated one.
//
// ifa/146's two questions: the demand alone decides WHETHER (no violation,
// no walk, no split); the constants only decide WHICH parts. A formal whose
// callers all pass the same constant, or none, is never nominated.
//
// The walk follows value flow backward: down into callees (a call result's
// backward link reaches the callee's return) and up into callers (a
// formal's in-edges), because the confluence where two constants meet can
// be on either side of the contour that consumes them. It is seeded only by
// violations, and it nominates only formals whose callers disagree on a
// constant, so reach alone never splits anything.
static int constdemand_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CONSTDEMAND"); e = v ? atoi(v) : 1; }
  return e;
}
static bool is_constant_cs(CreationSet *cs) { return cs && cs->sym && cs->sym->constant; }

// The branches `site` is CONTROL-DEPENDENT on: Code_IF nodes that can reach
// it, one of whose successors cannot. A branch both of whose arms lead to
// the site decides nothing about whether it runs, and seeding it would split
// on constants the violation does not depend on -- measured on `msp_ss`,
// where seeding every unfolded condition in the contour nominated `bslTxRx`'s
// `cmd`/`addr`/`length` and `SetRTS`'s `level`: errors 213 -> 263, passes
// 21 -> 36.
static void controlling_ifs(PNode *site, Vec<PNode *> &out) {
  if (!site) return;
  Vec<PNode *> seen, work;
  seen.set_add(site);
  work.add(site);
  for (int i = 0; i < work.n && i < 20000; i++)
    for (PNode *p : work.v[i]->cfg_pred)
      if (p && seen.set_add(p)) work.add(p);
  // `seen` is every node that reaches `site`, so when the backward walk was
  // not cut short, "does this successor reach the site" is membership. The
  // forward walk per successor was a fresh node set per branch arm: 78% of
  // ac_encode's compile and 54 GiB allocated (ifa/208).
  const bool whole = work.n < 20000;
  auto reaches = [&](PNode *from) {
    if (whole) return seen.set_in(from) != nullptr;
    Vec<PNode *> s2, w2;
    s2.set_add(from);
    w2.add(from);
    for (int i = 0; i < w2.n && i < 20000; i++) {
      if (w2.v[i] == site) return true;
      for (PNode *q : w2.v[i]->cfg_succ)
        if (q && s2.set_add(q)) w2.add(q);
    }
    return false;
  };
  for (PNode *p : work)
    if (p && p != site && p->code && p->code->kind == Code_IF && p->rvals.n && p->cfg_succ.n >= 2) {
      bool all = true;
      for (PNode *q : p->cfg_succ)
        if (q && !reaches(q)) { all = false; break; }
      if (!all) out.set_add(p);
    }
}

[[nodiscard]] static int split_for_constant_demand() {
  if (!constdemand_enabled()) return 0;
  const bool dbg = getenv("IFA_DBG_CONSTDEMAND") != nullptr;
  Vec<ATypeViolation *> viols;
  for (ATypeViolation *v : fa->type_violations)
    if (v && v->av && v->av->contour_is_entry_set && v->av->contour != GLOBAL_CONTOUR) viols.add(v);
  qsort(viols.v, viols.n, sizeof(viols[0]), [](const void *a, const void *b) {
    ATypeViolation *x = *(ATypeViolation **)a, *y = *(ATypeViolation **)b;
    if (x->av->id != y->av->id) return x->av->id < y->av->id ? -1 : 1;
    return (int)x->kind - (int)y->kind;
  });
  if (dbg) fprintf(stderr, "[constdemand] p=%d ENTER violations=%d in-contour=%d\n", analysis_pass,
                   fa->type_violations.set_count(), viols.n);
  int added = 0;
  auto nominate = [&](EntrySet *X, MPosition *p, ATypeViolation *why, EntrySet *back_to) {
    if (es_wants_constants(X, p)) return;
    Vec<CreationSet *> keys;
    bool nonconst = false;
    // ifa/223: entered DOWNWARD from `back_to`, only its call sites' edges
    // are demanded: they must carry a constant, and the formal must disagree.
    std::set<PNode *> sites;
    bool site_const = false;
    for (AEdge *e : X->edges) if (e && e->args.n) {
      AVar *ac = e->args.get(p);
      if (!ac || !ac->out || !ac->out->sorted.n) continue;
      bool c1 = ac->out->sorted.n == 1 && is_constant_cs(ac->out->sorted[0]);
      if (c1)
        keys.set_add(ac->out->sorted[0]);
      else
        nonconst = true;
      if (back_to && e->from == back_to && e->pnode) {
        sites.insert(e->pnode);
        if (c1) site_const = true;
      }
    }
    int nkeys = keys.set_count();
    if (back_to && constsite_enabled()) {
      // The demanded edges need not carry a constant themselves: a shared
      // contour's merged result can feed back into them (itertools.islice's
      // `nexti >= stop`), and separating them from the other callers is what
      // lets their own constants appear on the next pass.
      (void)site_const;
      if (!nkeys || nkeys + (nonconst ? 1 : 0) < 2) return;
      bool fresh = false;
      for (PNode *pn : sites)
        if (!es_site_wants_constants(X, p, pn)) { const_sites[X][p].insert(pn); fresh = true; }
      if (!fresh) return;
      ++const_demand_positions;
      ++added;
      if (dbg) {
        AVar *fav = X->args.get(p);
        fprintf(stderr, "[constdemand] p=%d es=%d fun=%s formal=%s SITES=%d (from es=%d) constants=%d%s <- viol av=%d kind=%d\n",
                analysis_pass, X->id, X->fun->sym && X->fun->sym->name ? X->fun->sym->name : "?",
                fav && fav->var && fav->var->sym && fav->var->sym->name ? fav->var->sym->name : "?", (int)sites.size(),
                back_to->id, nkeys, nonconst ? "+nonconst" : "", why->av->id, (int)why->kind);
      }
      return;
    }
    if (dbg && getenv("IFA_DBG_CONSTDEMAND")[0] == '2') {
      AVar *fav = X->args.get(p);
      fprintf(stderr, "  [constdemand-check] es=%d fun=%s formal=%s edges=%d constants=%d nonconst=%d\n", X->id,
              X->fun->sym && X->fun->sym->name ? X->fun->sym->name : "?",
              fav && fav->var && fav->var->sym && fav->var->sym->name ? fav->var->sym->name : "?", X->edges.n,
              nkeys, nonconst ? 1 : 0);
    }
    if (!nkeys || nkeys + (nonconst ? 1 : 0) < 2) return;
    X->const_positions.add(p);
    ++const_demand_positions;
    ++added;
    if (html_telemetry_on()) {
      Vec<CreationSet *> dense_keys;
      for (CreationSet *ck : keys) if (ck) dense_keys.add(ck);
      html_record_const_demand(fa, cur_split_stage, X, p, dense_keys, nonconst, why);
    }
    if (dbg) {
      AVar *fav = X->args.get(p);
      fprintf(stderr, "[constdemand] p=%d es=%d fun=%s formal=%s constants=%d%s <- viol av=%d kind=%d\n", analysis_pass,
              X->id, X->fun->sym && X->fun->sym->name ? X->fun->sym->name : "?",
              fav && fav->var && fav->var->sym && fav->var->sym->name ? fav->var->sym->name : "?", nkeys,
              nonconst ? "+nonconst" : "", why->av->id, (int)why->kind);
    }
  };
  for (ATypeViolation *v : viols) {
    EntrySet *E = (EntrySet *)v->av->contour;
    if (dbg && getenv("IFA_DBG_CONSTDEMAND")[0] == '2') {
      PNode *d = v->av->var ? v->av->var->def : nullptr;
      Code *c = d ? d->code : nullptr;
      PNode *sd = v->send && v->send->var ? v->send->var->def : nullptr;
      Code *sc = sd ? sd->code : nullptr;
      fprintf(stderr, "  [constdemand-viol] av=%d kind=%d var=%s in es%d(%s) at %s:%d send=%s:%d type={", v->av->id,
              (int)v->kind, v->av->var && v->av->var->sym && v->av->var->sym->name ? v->av->var->sym->name : "?", E->id,
              E->fun && E->fun->sym && E->fun->sym->name ? E->fun->sym->name : "?",
              c && c->filename() ? c->filename() : "?", c ? c->line() : 0, sc && sc->filename() ? sc->filename() : "-",
              sc ? sc->line() : 0);
      AType *t = v->type ? v->type : v->av->out;
      int k = 0;
      if (t)
        for (CreationSet *cs : t->sorted)
          if (cs && k++ < 12) fprintf(stderr, "%s%s#%d", k > 1 ? "," : "", cs->sym && cs->sym->name ? cs->sym->name : "?", cs->id);
      fprintf(stderr, "%s}\n", t && t->sorted.n > 12 ? ",..." : "");
    }
    // An int/float mix has its own demand (ifa/156's numeric split) and,
    // under --permissive, is answered by coercion and stays recorded, so
    // following it through content to its writers re-splits on constants
    // that cannot separate an int from a float. Measured: that alone was
    // +323 EntrySets on 12 corpus programs with every warning unchanged
    // (check__PYC_CONSTCS_1__ea9a60bc+1db79c33); with this test, the
    // content step is identical to the old walk on every column of all 77
    // (check__PYC_CONSTCS_1__ea9a60bc+4d3e2e96).
    bool numeric_mix_only = false;
    if (v->type) {
      Vec<Sym *> kinds;
      bool other = false;
      for (CreationSet *c : v->type->sorted) {
        if (!c || !c->sym || c->sym == sym_nil_type) continue;
        Sym *bt = to_basic_type(c->sym->type);
        if (!bt || !bt->num_kind) { other = true; break; }
        kinds.set_add(bt);
      }
      numeric_mix_only = !other && kinds.set_count() >= 2;
    }
    Vec<AVar *> seen, work;
    // Each contour on the walk remembers how it was entered. One entered
    // DOWNWARD (through a call result, from caller C) may only be left back
    // up into C: a shared callee like `__pyc_to_bool__` has hundreds of
    // callers, and climbing to all of them would walk every branch in the
    // program. A contour entered UPWARD (the violating one, or a caller of
    // one already free) may climb to all its callers -- that is where two
    // constants meet.
    Map<EntrySet *, EntrySet *> entered_from;  // absent: not yet on the walk
    Vec<PNode *> seeded_sites;                 // call sites whose controls are seeded
    Vec<EntrySet *> free_es;                   // entered upward: climb freely
    auto push = [&](AVar *a) {
      if (a && a->contour_is_entry_set && a->contour != GLOBAL_CONTOUR && seen.set_add(a)) work.add(a);
    };
    free_es.set_add(E);
    push(v->av);
    if (v->send && v->send->contour == E) push(v->send);
    // ifa/223: a demand on a VALUE (`getattr`'s name must be one constant,
    // P_prim_to_symbol) is answered by the value's own flow. Whether the
    // statement runs is not in question, so no branch condition is seeded,
    // here or at the call sites the walk climbs through. Seeding them sent
    // shedskin's visitor demand into int arithmetic in visit's callers.
    // The untyped RESULT of that to_symbol (a NOTYPE violation on it) is
    // the same demand seen one step later, and is treated as it.
    auto def_is_to_symbol = [](AVar *a) {
      return a && a->var && a->var->def && a->var->def->prim && a->var->def->prim->index == P_prim_to_symbol;
    };
    const bool value_demand =
        constsite_enabled() &&
        ((v->kind == ATypeViolation_kind::PRIMITIVE_ARGUMENT && def_is_to_symbol(v->send)) ||
         (v->kind == ATypeViolation_kind::NOTYPE && def_is_to_symbol(v->av)));
    if (dbg)
      fprintf(stderr, "[constdemand] p=%d viol av=%d kind=%d value_demand=%d send=%d prim=%s\n", analysis_pass, v->av->id,
              (int)v->kind, (int)value_demand, v->send ? v->send->id : -1,
              v->send && v->send->var && v->send->var->def && v->send->var->def->prim ? v->send->var->def->prim->name : "-");
    if (!value_demand) {
      PNode *site = (v->send && v->send->var) ? v->send->var->def : (v->av->var ? v->av->var->def : nullptr);
      // The site must be a statement of E's own function: a violation's
      // Var can be defined in another (a closure's captured variable), and
      // resolving that function's condition Var against E crashed make_AVar
      // on `sudoku4`.
      if (site && !E->fun->fa_all_PNodes.in(site)) site = nullptr;
      Vec<PNode *> ifs;
      controlling_ifs(site, ifs);
      for (PNode *pn : ifs) if (pn && E->fun->fa_if_PNodes.in(pn)) {
        AVar *c = make_AVar(pn->rvals.v[0], E);
        if (c && c->out && !(c->out->sorted.n == 1 && is_constant_cs(c->out->sorted[0]))) push(c);
      }
    }
    for (int i = 0; i < work.n && i < 20000; i++) {
      AVar *a = work.v[i];
      EntrySet *X = (EntrySet *)a->contour;
      if (MPosition *p = formal_position(a)) {
        // Up into the callers: a constant is often merged one level above
        // where it is consumed -- pylife's `LifeNode(self, 0, None)` and
        // `LifeNode(self, 1, None)` meet at the `__new__` wrapper's formal,
        // and `__init__`, which branches on it, has a single in-edge. A
        // formal's backward links ARE its callers' actuals.
        bool free = free_es.set_in(X);
        EntrySet *back_to = free ? nullptr : entered_from.get(X);
        // ifa/223: only a VALUE demand restricts to the demanded call site.
        // A control demand (a branch must fold) is answered through the
        // shared contour's other callers too: restricting it lost
        // tests/itertools_more's `nexti >= stop`.
        nominate(X, p, v, value_demand ? back_to : nullptr);
        // The formal's backward links are usually the per-edge filtered
        // copies of the argument, still in X, and a method call's receiver
        // arrives through the bound-method closure the frontend builds for
        // `recv.method` -- a CreationSet field. The caller's value is behind
        // those; look through them (a few links) to the first contour.
        std::function<void(AVar *, int)> climb = [&](AVar *c, int depth) {
          if (!c || c->contour == GLOBAL_CONTOUR || depth > 4) return;
          if (!c->contour_is_entry_set || c->contour == X) {
            for (AVar *d : c->backward) climb(d, depth + 1);
            return;
          }
          EntrySet *Y = (EntrySet *)c->contour;
          if (!free && Y != back_to) return;
          if (free && !entered_from.get(Y) && Y != E) free_es.set_add(Y);
          push(c);
        };
        for (AVar *b : a->backward) climb(b, 0);
        // ifa/049, ifa/178: control, not only data. The violating
        // statement's controlling conditions are seeded above, but only in
        // the violating contour. Climbing into a caller through a formal is
        // also climbing through a CALL SITE, and whether that site runs is
        // decided by the caller's own conditions -- `list.__lt__`'s
        // `while i < n` guards `self[i]`, whose `__getitem__` holds the
        // violation. Seed them by the same rule. Without this the demand
        // reached them only through cascade violations at the call site
        // (an untyped `self[i] < l[i]`), so it depended on the cascade.
        for (AEdge *e : X->edges) if (!value_demand && e && e->from && e->pnode && e->from != X) {
          EntrySet *Y = e->from;
          if (!free && Y != back_to) continue;
          if (!seeded_sites.set_add(e->pnode)) continue;
          if (!Y->fun->fa_all_PNodes.in(e->pnode)) continue;
          if (free && !entered_from.get(Y) && Y != E) free_es.set_add(Y);
          Vec<PNode *> ifs;
          controlling_ifs(e->pnode, ifs);
          for (PNode *pn : ifs) if (pn && Y->fun->fa_if_PNodes.in(pn)) {
            AVar *c = make_AVar(pn->rvals.v[0], Y);
            if (c && c->out && !(c->out->sorted.n == 1 && is_constant_cs(c->out->sorted[0]))) push(c);
          }
        }
        continue;
      }
      auto descend = [&](AVar *b) {
        if (!b || b->contour == GLOBAL_CONTOUR) return;
        // ifa/134: through a CreationSet's content to the values WRITTEN into
        // it. A violation on an element or member read is a demand on what
        // was stored there, and the stores run in function contours whose own
        // conditions decide whether they run. `Pot.__init__` appends ints
        // through `self.labels` only when `n > 2`; if `n` is merged into a
        // shared `int.__gt__` contour, the branch does not fold and the ints
        // reach the caller's str list (tests/record_member_shared_constructor).
        // A writer's contour climbs to all its callers: they are the sites
        // that store into this content, which is where constants meet.
        if (!b->contour_is_entry_set) {
          if (!numeric_mix_only)
            for (AVar *w : b->backward)
              if (w && w->contour_is_entry_set && w->contour != GLOBAL_CONTOUR) {
                free_es.set_add((EntrySet *)w->contour);
                push(w);
              }
          return;
        }
        EntrySet *Y = (EntrySet *)b->contour;
        if (Y != X && !free_es.set_in(Y) && !entered_from.get(Y)) entered_from.put(Y, X);
        push(b);
      };
      for (AVar *b : a->backward) descend(b);
      // A call's result reaches its caller through the result AVar's
      // `lvalue` (collect_type_confluences walks the same chain).
      if (a->lvalue) descend(a->lvalue);
      // An operand that SELECTS rather than flows: `index_object(self, key)`
      // returns one of the record's fields, so its backward links reach the
      // fields and never `key` -- and `key`'s callers passing 0 and 1 is
      // exactly the disagreement a heterogeneous `t[0]` / `t[1]` needs split
      // (tests/tuple_list_mix without the annotation on list.__getitem__).
      // Only the key: following every primitive operand widened the walk
      // enough to cost `rubik` 15.6 s -> 34 s in extra nominations.
      if (a->var && a->var->def && a->var->def->prim && a->var->def->prim->index == P_prim_index_object &&
          X->fun->fa_all_PNodes.in(a->var->def)) {
        PNode *d = a->var->def;
        int o = d->rvals.v[0]->sym == sym_primitive ? 2 : 1;
        if (d->rvals.n > o + 1) push(make_AVar(d->rvals[o + 1], X));
      }
      // The same for a STORE: `set_index_object(self, key, value)` writes
      // the field `key` selects, and the walk reaches the store through
      // the value it wrote (its tval, a writer of the field). Two stores
      // through one `list.__setitem__` contour, `a[3] = int` and
      // `a[4] = int`, have identical types, so nothing else separates them:
      // with the key merged to {3, 4} neither store is constant-indexed, and
      // each writes every field of the record -- a list `[int x6, list]`
      // then reads `{int, list}` at index 6 (tests/termios_fcntl.py's
      // `a[3] = a[3] & ~ICANON; a[4] = B9600`). The key's callers
      // disagreeing on a constant is the demand's answer.
      if (a->var && a->var->is_internal)
        if (PNode *d = set_index_tval_store.get(a->var))
          if (X->fun->fa_all_PNodes.in(d)) {
            int o = d->rvals.v[0]->sym == sym_primitive ? 2 : 1;
            if (d->rvals.n > o + 1) push(make_AVar(d->rvals[o + 1], X));
          }
    }
    if (dbg && getenv("IFA_DBG_CONSTDEMAND")[0] >= '2')
      fprintf(stderr, "  [constdemand-walk] viol av=%d kind=%d es=%d fun=%s reached=%d\n", v->av->id, (int)v->kind,
              E->id, E->fun->sym && E->fun->sym->name ? E->fun->sym->name : "?", work.n);
  }
  return added ? 1 : 0;
}

// ifa/170: RETIRE A CONTOUR WHOSE DISTINCTION HAS EVAPORATED.
//
// A split is decided on the types of the pass it happens in, and pass-0
// types are imprecise: voronoi's Mersenne Twister got two `int.__add__`
// contours from an `{int, float}` union that IFA's minimal start put there
// (`float` inherits `int.__add__`), and once float separated, both converged
// to `[int64][int64]`. Nothing took the split back. Each pass re-derives
// every type from bottom, so retiring such a contour costs nothing in
// soundness; only the DECISION persisted, and it is stale.
//
// Two contours of one function are merged only when NOTHING observes a
// difference between them:
//   - every AVar of the function has the same converged type in both, every
//     creation point maps to the same CreationSets, and the filters and the
//     lexical display agree. Then no demand computed from the state can
//     separate them;
//   - no violation is outstanding anywhere this pass, so the types are the
//     program's, not a widening still in progress;
//   - no CreationSet either contour creates carries a live demand (an
//     irrepresentable element, a pure int/float mix). A call-site split
//     made FOR such a CreationSet leaves two contours whose state is
//     identical until route 4 acts on the next pass -- the creation point
//     in the new contour joins its parent's CreationSet -- and merging them
//     would undo the means before it serves its end.
// The younger contour's in-edges move to the older, the same calls a split
// uses in reverse; with no in-edges it is not reached next pass, and its
// out-edges, cleared every pass, carry nothing. Ledger routes that name it
// are pointed at the survivor, so a re-derived split cannot route back
// into the empty contour.
//
// Stop condition (ifa/170): if a merged pair is split again on the next
// pass, the split had a live demand this test misread -- find it, do not
// add hysteresis. IFA_DBG_ESMERGE logs every merge so that is visible.
static int esmerge_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_ESMERGE"); e = v ? atoi(v) : 1; }
  return e;
}
static bool es_state_equal(EntrySet *x, EntrySet *y) {
  if (x->display.n != y->display.n) return false;
  for (int i = 0; i < x->display.n; i++) if (x->display[i] != y->display[i]) return false;
  {
    Vec<MPosition *> keys;
    form_Map(MapElemMPositionAType, m, x->filters) if (m->key) keys.set_add(m->key);
    form_Map(MapElemMPositionAType, m, y->filters) if (m->key) keys.set_add(m->key);
    for (MPosition *k : keys) if (k && x->filters.get(k) != y->filters.get(k)) return false;
  }
  for (Var *v : x->fun->fa_all_Vars) {
    if (!v) continue;
    AVar *a = make_AVar(v, x), *b = make_AVar(v, y);
    if (a == b) continue;  // resolved outside both (an enclosing scope, a global)
    if (!a || !b || a->out != b->out) return false;
    // A coerced AVar's type is the coercion's, not the program's: an int
    // contour and a float contour both read float64 once one is widened.
    // Measured: merging those put `random.py:135` and `sudoku2.py:235`
    // back into int/float unions (neural2 and sudoku2 +1 warning each).
    if (a->num_coerce || b->num_coerce || (a->lvalue && a->lvalue->num_coerce) ||
        (b->lvalue && b->lvalue->num_coerce))
      return false;
    if (!a->cs_map != !b->cs_map) return false;
    if (a->cs_map) {
      form_Map(CSMapElem, m, *a->cs_map) if (m->key && b->cs_map->get(m->key) != m->value) return false;
      form_Map(CSMapElem, m, *b->cs_map) if (m->key && a->cs_map->get(m->key) != m->value) return false;
    }
  }
  return true;
}
static bool es_creates_demanded(EntrySet *es) {
  for (CreationSet *cs : es->creates) {
    if (!cs || !cs->sym) continue;
    if (cs_elem_irrepresentable(cs)) return true;
    Vec<AVar *> mix;
    cs_numeric_mix_content(cs, mix);
    if (mix.n) return true;
  }
  return false;
}
static uint es_state_hash(EntrySet *es) {
  uint h = es->display.n;
  for (Var *v : es->fun->fa_all_Vars)
    if (v) {
      AVar *a = make_AVar(v, es);
      h = h * 31 + (uint)(a && a->out ? a->out->hash : 0);
    }
  return h;
}
[[nodiscard]] static int merge_equivalent_entry_sets() {
  if (!esmerge_enabled()) return 0;
  if (fa->type_violations.set_count()) return 0;
  const bool dbg = getenv("IFA_DBG_ESMERGE") != nullptr;
  int merged = 0;
  // Contours a split stage made or routed a group into THIS pass: that
  // stage still asserts the distinction, by its own definition, so it is a
  // live demand even when the converged state shows none. Measured on
  // minilight: merges created a setter confluence in `__getitem__`
  // es=887, the setter stage split it off every pass (`SPLIT ES 887
  // setters ... -> 2831`), and the merge folded it back -- 1,969 merges
  // and the pass cap (35 passes -> 102). The setter criterion carries no
  // type condition (ifa/146), which is why the state cannot see it.
  std::set<EntrySet *> asserted;
  for (int b = 0; b < fa->split_ledger.n; b++)
    for (auto *c = fa->split_ledger.v[b].value.head; c; c = c->cdr) {
      SplitDecision *d = c->car;
      if (!d) continue;
      if (d->last_route_pass == analysis_pass && d->last_route_product) asserted.insert(d->last_route_product);
      if (d->pass_made == analysis_pass && d->product) asserted.insert(d->product);
    }
  std::map<Fun *, std::vector<EntrySet *>> by_fun;
  for (EntrySet *es : fa->ess)
    if (es && es->fun && !es->split) {
      int n = 0;
      for (AEdge *e : es->edges) if (e && e->args.n) ++n;
      if (n) by_fun[es->fun].push_back(es);
    }
  for (auto &fv : by_fun) {
    std::vector<EntrySet *> &v = fv.second;
    if (v.size() < 2) continue;
    std::sort(v.begin(), v.end(), [](EntrySet *a, EntrySet *b) { return a->id < b->id; });
    std::vector<uint> h(v.size());
    for (size_t i = 0; i < v.size(); i++) h[i] = es_state_hash(v[i]);
    std::vector<bool> gone(v.size(), false);
    for (size_t i = 0; i < v.size(); i++) {
      if (gone[i]) continue;
      EntrySet *X = v[i];
      for (size_t j = i + 1; j < v.size(); j++) {
        if (gone[j] || h[j] != h[i]) continue;
        EntrySet *Y = v[j];
        if (!es_state_equal(X, Y)) continue;
        if (es_creates_demanded(X) || es_creates_demanded(Y)) continue;
        if (asserted.count(X) || asserted.count(Y)) continue;
        Vec<AEdge *> moving;
        for (AEdge *e : Y->edges) if (e) moving.add(e);
        qsort_by_id(moving);
        PendingAEdgeEntrySetsMap pending;
        for (AEdge *e : moving)
          if (e->from)
            form_Map(MapElemAEdgeEntrySets, m, e->from->pending_es_backedge_map) if (m->key)
                map_set_add(pending, m->key, m->value);
        for (AEdge *e : moving) {
          e->to = 0;
          e->filtered_args.clear();
          Y->edges.del(e);
          set_entry_set(e, X);
          record_backedges(e, Y, pending);
        }
        for (int b = 0; b < fa->split_ledger.n; b++)
          for (auto *c = fa->split_ledger.v[b].value.head; c; c = c->cdr) {
            SplitDecision *d = c->car;
            if (!d) continue;
            if (d->product == Y) d->product = X;
            if (d->last_route_product == Y) d->last_route_product = X;
          }
        typedef MapElem<EntrySet *, EntrySet *> RouteLastElem;
        typedef MapElem<EntrySet *, Vec<EntrySet *> *> RouteAdjElem;
        form_Map(RouteLastElem, m, fa->route_last) if (m->value == Y) m->value = X;
        form_Map(RouteAdjElem, m, fa->route_adj) if (m->value)
            for (int k = 0; k < m->value->n; k++) if (m->value->v[k] == Y) m->value->v[k] = X;
        Y->split = X;
        esblock_note_merge(Y, X);
        gone[j] = true;
        ++merged;
        log(LOG_SPLITTING, "MERGE ES %d into %d (%s) edges %d\n", Y->id, X->id,
            X->fun->sym->name ? X->fun->sym->name : "", moving.n);
        if (dbg)
          fprintf(stderr, "[esmerge] p=%d fun=%s es=%d -> es=%d edges=%d\n", analysis_pass,
                  X->fun->sym && X->fun->sym->name ? X->fun->sym->name : "?", Y->id, X->id, moving.n);
      }
    }
  }
  return merged ? 1 : 0;
}

// ifa/170 step 3: the same, for data contours. Two CreationSets of one
// class whose converged CONTENT agrees -- every member, the element, the
// arity -- carry no distinction anything could observe, so they are
// compatible and one is retired. This is the split-back direction of
// PYC_CSREJOIN (which only re-joins never-split mints). bh's Vec3 was 18 of
// 20 contours byte-identical across all 29 members before route 4's fan was
// removed (ifa/144); nothing collapsed them.
//
// The content is compared by POINTER, so a container of `Vec3#a` and one of
// `Vec3#b` differ until the Vec3s themselves merge. That is the intended
// order: leaves first, and the containers on a later quiet pass.
//
// Same conditions as the EntrySet merge, for the same measured reasons: no
// violation outstanding, no coerced member, same setter classes, no live
// demand on either (an irrepresentable element, a numeric mix), and not a
// product a ledger decision made or routed into on this pass.
//
// Merging re-points each of the younger's creation points (`defs`, through
// `cs_map`, the way split_css moves them) at the older; the next pass
// re-derives the survivor's content from all of them.
static int csmerge_enabled() {
  static int e = -1;
  if (e < 0) { cchar *v = getenv("PYC_CSMERGE"); e = v ? atoi(v) : 0; }
  return e;
}
static AVar *cs_member(CreationSet *cs, AVar *of) { return of && of->var ? of->var->avars.get(cs) : nullptr; }
static bool cs_av_equal(AVar *a, AVar *b) {
  if (!a || !b) return a == b;
  if (a->out != b->out) return false;
  if (a->num_coerce || b->num_coerce) return false;
  return true;
}
static bool cs_state_equal(CreationSet *x, CreationSet *y) {
  if (x->sym != y->sym || x->static_arity != y->static_arity || x->no_static_arity != y->no_static_arity) return false;
  if (x->clone_for_constants != y->clone_for_constants || x->tuple_able != y->tuple_able) return false;
  if (x->vars.n != y->vars.n) return false;
  for (AVar *a : x->vars) {
    AVar *b = cs_member(y, a);
    if (!b || !y->vars.in(b) || !cs_av_equal(a, b)) return false;
  }
  if (x->added_element_var != y->added_element_var) return false;
  if (x->added_element_var && !cs_av_equal(get_element_avar(x), get_element_avar(y))) return false;
  return true;
}
static uint cs_state_hash(CreationSet *cs) {
  uint h = cs->vars.n * 7 + (uint)cs->static_arity;
  for (AVar *a : cs->vars) h = h * 31 + (uint)(a && a->out ? a->out->hash : 0);
  if (cs->added_element_var) {
    AVar *e = get_element_avar(cs);
    h = h * 31 + (uint)(e && e->out ? e->out->hash : 0);
  }
  return h;
}
static bool cs_demanded(CreationSet *cs) {
  if (cs_elem_irrepresentable(cs)) return true;
  Vec<AVar *> mix;
  cs_numeric_mix_content(cs, mix);
  return mix.n != 0;
}
[[nodiscard]] static int merge_equivalent_creation_sets() {
  int mode = csmerge_enabled();
  if (!mode) return 0;
  if (fa->type_violations.set_count()) return 0;
  const bool dbg = getenv("IFA_DBG_CSMERGE") != nullptr;
  std::set<CreationSet *> asserted;
  for (int b = 0; b < fa->split_ledger.n; b++)
    for (auto *c = fa->split_ledger.v[b].value.head; c; c = c->cdr) {
      SplitDecision *d = c->car;
      if (d && d->cs_product && (d->pass_made == analysis_pass || d->last_route_pass == analysis_pass))
        asserted.insert(d->cs_product);
    }
  // Closures are excluded: a closure CreationSet is a partial application of
  // its ONE creation point, whose node supplies the call's argument names
  // (partial_application asserts `cs->defs.n == 1`). Two closures with equal
  // content but different defs are not the same application.
  std::map<Sym *, std::vector<CreationSet *>> by_sym;
  for (CreationSet *cs : fa->css)
    if (cs && cs->sym && cs->defs.n && cs->sym != sym_closure &&
        !(cs->sym->abstract_type && cs == cs->sym->abstract_type->v[0]))
      by_sym[cs->sym].push_back(cs);
  int merged = 0, pairs = 0;
  for (auto &sv : by_sym) {
    std::vector<CreationSet *> &v = sv.second;
    if (v.size() < 2) continue;
    std::sort(v.begin(), v.end(), [](CreationSet *a, CreationSet *b) { return a->id < b->id; });
    std::vector<uint> h(v.size());
    for (size_t i = 0; i < v.size(); i++) h[i] = cs_state_hash(v[i]);
    std::vector<bool> gone(v.size(), false);
    for (size_t i = 0; i < v.size(); i++) {
      if (gone[i]) continue;
      CreationSet *X = v[i];
      if (cs_demanded(X) || asserted.count(X)) continue;
      for (size_t j = i + 1; j < v.size(); j++) {
        if (gone[j] || h[j] != h[i]) continue;
        CreationSet *Y = v[j];
        if (!cs_state_equal(X, Y) || cs_demanded(Y) || asserted.count(Y)) continue;
        ++pairs;
        gone[j] = true;
        if (dbg)
          fprintf(stderr, "[csmerge] p=%d sym=%s cs=%d -> cs=%d defs=%d%s\n", analysis_pass,
                  X->sym->name ? X->sym->name : "?", Y->id, X->id, Y->defs.n, mode == 2 ? " (census)" : "");
        if (mode == 2) continue;
        Vec<AVar *> moving;
        for (AVar *d : Y->defs) if (d) moving.add(d);
        for (AVar *d : moving) {
          if (d->cs_map && d->cs_map->get(Y->sym) == Y) d->cs_map->put(Y->sym, X);
          X->defs.set_add(d);
        }
        Y->defs.clear();
        for (int b = 0; b < fa->split_ledger.n; b++)
          for (auto *c = fa->split_ledger.v[b].value.head; c; c = c->cdr)
            if (c->car && c->car->cs_product == Y) c->car->cs_product = X;
        ++merged;
        log(LOG_SPLITTING, "MERGE CS %d into %d (%s) defs %d\n", Y->id, X->id, X->sym->name ? X->sym->name : "",
            moving.n);
      }
    }
  }
  if (dbg && pairs) fprintf(stderr, "[csmerge] p=%d pairs=%d merged=%d\n", analysis_pass, pairs, merged);
  return merged ? 1 : 0;
}

// ifa/148 probe: have the derived types moved since the previous pass? See
// the comment at the use in run_split_stages. `aa` is only printed.
static bool formal_types_moved(int aa) {
  unsigned long h = 0;
  int i = 0;
  for (EntrySet *es : fa->ess)
    if (es && es->fun) {
      form_MPositionAVar(x, es->args) {
        if (!x->key->is_positional() || !x->value || !x->value->out) continue;
        h += (unsigned long)(uintptr_t)x->value->out->type * open_hash_primes[i++ % 256];
      }
    }
  static unsigned long prev_state_hash = 0;
  static int prev_state_pass = -1;
  // ifa/148: WHICH positions moved, on a pass where nothing split.
  if (getenv("IFA_DBG_TYPEWHAT")) {
    static Map<AVar *, AType *> prevt;
    static int prevt_pass = -1;
    int changed = 0, shown = 0;
    for (EntrySet *es : fa->ess)
      if (es && es->fun) {
        form_MPositionAVar(x, es->args) {
          if (!x->key->is_positional() || !x->value || !x->value->out) continue;
          AType *now = x->value->out->type;
          AType *was = prevt.get(x->value);
          if (prevt_pass == analysis_pass - 1 && was && was != now) {
            ++changed;
            if (shown++ < 6) {
              fprintf(stderr, "[typewhat] p=%d es=%d fun=%s var=%s was:", analysis_pass, es->id,
                      (es->fun->sym && es->fun->sym->name) ? es->fun->sym->name : "?",
                      (x->value->var && x->value->var->sym && x->value->var->sym->name)
                          ? x->value->var->sym->name : "(anon)");
              for (CreationSet *c : was->sorted)
                if (c && c->sym) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
              fprintf(stderr, "  now:");
              for (CreationSet *c : now->sorted)
                if (c && c->sym) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
              fprintf(stderr, "\n");
            }
          }
          prevt.put(x->value, now);
        }
      }
    prevt_pass = analysis_pass;
    if (changed)
      fprintf(stderr, "[typewhat] p=%d positions_changed=%d (stages aa=%d)\n", analysis_pass, changed,
              aa);
  }
  if (getenv("IFA_DBG_TYPEMOVE"))
    fprintf(stderr, "[typemove] p=%d ess=%d positions=%d hash=%lu prev=%lu prevpass=%d moved=%d aa=%d\n",
            analysis_pass, fa->ess.n, i, h, prev_state_hash, prev_state_pass,
            (prev_state_pass == analysis_pass - 1 && h != prev_state_hash) ? 1 : 0, aa);
  const bool moved = prev_state_pass == analysis_pass - 1 && h != prev_state_hash;
  prev_state_hash = h;
  prev_state_pass = analysis_pass;
  return moved;
}

[[nodiscard]] static int run_split_stages() {
  dbg_es_per_fun();
  int analyze_again = 0;
  // Issue 033 M0: per-stage wall-clock measurement. `stage_timer`
  // is lapped at each stage boundary below (whether or not that
  // stage found work) so fa->stage_time[] accumulates the true
  // cost of every stage visited this pass, not just the winning
  // one -- that's what makes a plateau's cost breakdown legible.
  Timer stage_timer;
  compute_recursive_entry_sets();
  compute_recursive_entry_creation_sets();
  clear_splits();
  // ifa/133: this pass's crop of CS-contour type confluences. Cleared
  // here rather than in split_ess_for_type, which runs twice a pass (once
  // for stage 1, once for stage 5's refinable violations) -- clearing per
  // call would drop stage 1's findings before the last rung sees them.
  tc_cs_dropped.clear();
  ed_applied.clear();  // ifa/157
  // Snapshots taken before each split_* call so the sidecar can record
  // the delta this stage produced. See fa_events_storage / record_fa_event.
  //
  // TWO snapshots, because the sidecar and the probe want different
  // questions answered.
  //
  // `ess0`/`css0` are the LIVE population (`fa->ess` / `fa->css`), which is
  // what the fa-converge goldens display. Those two vectors are rebuilt
  // only by `collect_results` (fa.cc:4830),
  // which runs once per pass BEFORE any splitting, so during this function
  // they are a frozen snapshot and every delta computed from them is
  // structurally zero WITHIN a pass -- before == after, always.
  //
  // So `PYC_DBG_STAGEDELTA`'s `d_ess`/`d_css` are computed off
  // `census.stage_aes0`/`census.stage_acs0` instead, snapshots of `all_entry_sets` /
  // `all_creation_sets`. Those are appended by the EntrySet and CreationSet
  // constructors themselves, so they move the moment a stage creates a
  // contour, which is the question the probe exists to answer.
  //
  // ifa/133, 2026-09-06: this was measured, not reasoned. CS_DEF_PARTITION
  // minted five CreationSets on ifa/133's reproducer and the probe still
  // printed `d_css=0`. **Any conclusion drawn from a pre-2026-09-06
  // `d_ess`/`d_css` reading is void**, including "this stage claims
  // progress but moves nothing" -- on `sha` that reading inverted once the
  // meter worked (TYPE_CONFL turned out to be doing real work, d_ess=66).
  //
  // NOT unified deliberately: `all_*` never shrinks, so it is an allocation
  // count, not a live population (measured: css 12 live vs 115 allocated on
  // one fixture). Making the sidecar report it would change what the
  // fa-converge goldens MEAN, which is a design decision and not this
  // change. The goldens' own `ess=A→B` is a within-pass tautology and worth
  // revisiting on its own terms.
  int ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
      census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
  Vec<AVar *> confluences;
  // 0) re-take routing decisions that went stale (reroute_uncovered_edges).
  //    Not a split: it mints nothing, and the next pass re-routes.
  analyze_again = reroute_uncovered_edges();
  // 1) split EntrySets based on type using AVar::out
  if (!analyze_again) {
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
      census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    collect_type_confluences(confluences);
    // issues/196 probe: PYC_DBG_CONFLDUMP=1 lists every confluence this
    // stage is handed -- function, contour, variable, where, and its type
    // -- on passes where the confluence count changed. Sort and diff two
    // runs to see which confluences a frontend change added.
    if (getenv("PYC_DBG_CONFLDUMP")) {
      static int last_n = -1;
      if (confluences.n != last_n) {
        last_n = confluences.n;
        for (AVar *av : confluences) {
          EntrySet *es = av->contour_is_entry_set ? (EntrySet *)av->contour : nullptr;
          Sym *vs = av->var ? av->var->sym : nullptr;
          fprintf(stderr, "CONFLDUMP p=%d n=%d fn=%s es=%d var=%s formal=%d at %s:%d type:", analysis_pass,
                  confluences.n, es && es->fun && es->fun->sym && es->fun->sym->name ? es->fun->sym->name : "?",
                  es ? es->id : -1, vs && vs->name ? vs->name : "?", av->var && av->var->is_formal ? 1 : 0,
                  vs && vs->ast ? vs->ast->pathname() : "?", vs && vs->ast ? vs->ast->line() : 0);
          for (CreationSet *c : av->out->type->sorted) fprintf(stderr, " %s", c->sym->name ? c->sym->name : "?");
          fprintf(stderr, "\n");
        }
      }
    }
    cur_split_stage = (int)FAPassStage::TYPE_CONFLUENCE;
    analyze_again = split_ess_for_type(confluences, SPLIT_EDGES);
    fa->stage_time[(int)FAPassStage::TYPE_CONFLUENCE] += stage_timer.lap();
    // ifa/issues/055: a stage that returns "made progress" while the
    // contour counts do not move keeps the whole cascade alive and
    // starves every later stage. Report the claim next to the effect.
    if (getenv("PYC_DBG_STAGEDELTA"))
      fprintf(stderr, "STAGEDELTA p=%d TYPE_CONFL returned=%d confluences=%d d_ess=%d d_css=%d viol=%d\n",
              analysis_pass, analyze_again, confluences.n, fa->all_entry_sets.n - census.stage_aes0, fa->all_creation_sets.n - census.stage_acs0,
              fa->type_violations.set_count());
    log(LOG_SPLITTING, "split_ess_for_type %d\n", analyze_again);
    if (analyze_again) {
      record_fa_event(FAPassStage::TYPE_CONFLUENCE, analyze_again, ess0, css0, viol0);
      ++fa->stage_progress_count[(int)FAPassStage::TYPE_CONFLUENCE];
    }
  }
  // 1a) Give a CreationSet that arrived after a partition, and so fits no
  // part's filter, a route (pyc issues/226). Until it has one its dispatch is
  // lost and what the call derives is short a type, so the stages below would
  // act on types that are not the program's. This was the first thing stage 5
  // did, behind the cascade gate, too late for the fresh Constant copies the
  // synthesized `__deepcopy__` makes (tests/ast_deepcopy_late_copies.py). Only
  // once stage 1 is idle: before that the newcomers are still moving, and
  // routing each pass's made more of them (221 errors on that program).
  if (!analyze_again) {
    const int aes0 = fa->all_entry_sets.n;
    analyze_again = repair_filtered_edge_coverage();
    if (analyze_again && getenv("PYC_DBG_STAGEDELTA"))
      fprintf(stderr, "STAGEDELTA p=%d EDGE_REPAIR returned=1 d_ess=%d d_css=0 viol=%d\n", analysis_pass,
              fa->all_entry_sets.n - aes0, fa->type_violations.set_count());
  }
  // 1b) ifa/issues/074 (PYC_CPA): cartesian-product naming. Placed right
  // after stage 1 and gated the same way, because this is exactly the
  // situation it exists for: TYPE_CONFLUENCE found no confluence, yet a
  // formal still holds a union -- which is the union-as-a-contour-name
  // fixed point (every edge carries the union, so etype == stype and
  // there is nothing for a type test to see). Fanning here also puts it
  // where MARK_TYPE used to act, which is the point: it replaces the
  // depth proxy with the name.

  // ifa/146 E, 2026-09-08: the CARTESIAN_PRODUCT stage (PYC_CPA) was REMOVED
  // as arbitrary splitting, on the author's objection that it "isn't pure
  // demand".
  //
  // It fanned a contour into one filtered contour per single CreationSet
  // whenever a positional formal's live type held 2..N CreationSets. That
  // trigger asks for no demand at all -- the function contained zero
  // references to violation, irrepresentable, dispatch or unresolved -- so
  // it fired whether or not anything downstream was harmed by the union.
  // A union's EXISTENCE is a fact about the program, not a demand; a demand
  // is something OBSERVING a distinction and being unable to proceed.
  // (I first cleared CPA by mistaking the one for the other; see ifa/146 E.)
  //
  // What subsumes it: CPA gropes at dispatch precision, and in
  // single-dispatch OOP the position that determines dispatch is the
  // RECEIVER, needing separation only where dispatch fails to resolve.
  // Demand plus dispatch-aware receiver filtering reaches every case this
  // reached, fires only where resolution is blocked, and acts on the one
  // position that decides it -- a strictly smaller partition for the same
  // answer.
  // 2) split EntrySets based on type using marks
  // Issue 033 S5 M2: REVERTED to the original short-circuit
  // (`if (!analyze_again)`) 2026-07-11. The "unlock stage 2
  // unconditionally" variant was landed, verified against pyc C/LLVM
  // 179/0, all 16 ifa-test phases, and a shedskin corpus sweep
  // (23->25 compiled, strict superset) -- but none of those exercise
  // a long-running, many-pass program, and it turned out to
  // segfault fysphun.py (a shedskin corpus member, previously a
  // clean 18-pass/0-violation convergence) partway through pass 15,
  // deterministically, in `Vec<CreationSet*>::begin()`. Confirmed by
  // bisection against the M1-only commit (no crash there) that this
  // stage-2 change is the proximate cause; the precise mechanism
  // (why a many-pass program specifically) was not pinned down
  // before reverting -- see the issue 033 doc for what's known and
  // the open trail for a future attempt. Lesson for next time:
  // "safe" per the standard suite + one corpus sweep is not
  // sufficient evidence for a change to extend_analysis; the
  // fixtures and pyc test corpus are all short-running, and this
  // bug only manifested many passes in on a numerically-heavy
  // program.
  if (!analyze_again) {
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
      census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    cur_split_stage = (int)FAPassStage::MARK_TYPE;
    // ifa/146 D, 2026-09-08: MARK_TYPE removed. Mark distance is
    // depth-from-a-generating-AVar -- provenance, so no type tuple can name
    // what it separates (CLAUDE.md, "Provenance is never the answer"). It
    // had been switched OFF by `PYC_NOMARK`'s default since 2026-08-15;
    // under ifa/146's delete-don't-default rule the stage goes too.
    analyze_again = 0;
    fa->stage_time[(int)FAPassStage::MARK_TYPE] += stage_timer.lap();
    if (analyze_again) {
      record_fa_event(FAPassStage::MARK_TYPE, analyze_again, ess0, css0, viol0);
        if (getenv("PYC_DBG_STAGEDELTA"))
          fprintf(stderr, "STAGEDELTA p=%d MARK_TYPE    returned=%d d_ess=%d d_css=%d viol=%d\n", analysis_pass,
                analyze_again, fa->all_entry_sets.n - census.stage_aes0, fa->all_creation_sets.n - census.stage_acs0, fa->type_violations.set_count());
      ++fa->stage_progress_count[(int)FAPassStage::MARK_TYPE];
    }
  }
  log(LOG_SPLITTING, "split_ess_for_mark_type %d\n", analyze_again);
  // 3) ifa/196: Stage 3 (SETTER / SETTER_OF_SETTER) is retired. Route 4
  // (CS_DEF_PARTITION) takes Stage 3's slot before Stage 5 (VIOLATION) so
  // CreationSet demands are resolved before VIOLATION shreds callers on
  // transient mixed-type unions. The SETTER and SETTER_OF_SETTER FAPassStage
  // enum slots stay, unused, so stage numbering does not move.
  {
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
    census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    cur_split_stage = (int)FAPassStage::CS_DEF_PARTITION;
    int cs_def_r = split_css_by_defs(!analyze_again);
    if (!cs_def_r && !analyze_again) cs_def_r = split_css_by_sites();
    if (!cs_def_r && !analyze_again) cs_def_r = split_css_by_stores();
    if (!cs_def_r && !analyze_again) cs_def_r = split_css_by_roots();
    fa->stage_time[(int)FAPassStage::CS_DEF_PARTITION] += stage_timer.lap();
    if (cs_def_r) {
      record_fa_event(FAPassStage::CS_DEF_PARTITION, cs_def_r, ess0, css0, viol0);
      if (getenv("PYC_DBG_STAGEDELTA"))
        fprintf(stderr, "STAGEDELTA p=%d CS_DEF_PARTITION returned=%d d_ess=%d d_css=%d viol=%d\n", analysis_pass,
                cs_def_r, fa->all_entry_sets.n - census.stage_aes0, fa->all_creation_sets.n - census.stage_acs0,
                fa->type_violations.set_count());
      ++fa->stage_progress_count[(int)FAPassStage::CS_DEF_PARTITION];
      analyze_again = 1;
    }
  }
  log(LOG_SPLITTING, "split_css_by_defs %d\n", analyze_again);
  // 4) split based on setters of type using marks.
  //
  // ifa/146 D, 2026-10-13: the MARK_SETTER / MARK_SETTER_OF_SETTER stage is
  // REMOVED, with the mark scaffolding (build_joint_type_marks,
  // collect_cs_marked_confluences, AKIND_MARK, AVar::mark_map,
  // different_marked_args). Marks are depth-from-a-generating-AVar:
  // provenance. It had survived because `voronoi2` failed without it; that
  // was codegen dropping `NULL` for `sym_nil` (fixed at cg.cc, `v->sym ==
  // sym_nil || v->type == sym_nil_type`), and voronoi2 now compiles without
  // the stage in fewer passes (32 -> 25).
  //
  // Same-binary corpus `check` A/B (check__default__7b644df7+0f0a43ce vs
  // check__PYC_NOMARKSETTER_1__7b644df7+6900e5ef): verdicts and warning
  // counts identical on all 77 programs; EntrySets 31,094 -> 28,921 (-7.0%),
  // CreationSets 120,841 -> 112,539 (-6.9%), container CSs 2,735 -> 2,671,
  // compile wall 2,590 -> 2,279 s (-12%). plcfrs, the program it was kept
  // for, goes 94 -> 67 passes. The FAPassStage values stay, unused, so stage
  // numbering does not move.
  if (getenv("IFA_DBG_STAGE5"))
    fprintf(stderr, "[stage5] p=%d analyze_again=%d -> %s (violations=%d)\n", analysis_pass, analyze_again,
            !analyze_again ? "RUNS" : "starved",
            fa->type_violations.set_count());
  if (!analyze_again) {
    // 5) split AEdges(s) and EntrySet(s) for violations based on type using
    // dynamic dispatch
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
      census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    cur_split_stage = (int)FAPassStage::VIOLATION;
    analyze_again = split_for_violations(fa->type_violations) || analyze_again;
    fa->stage_time[(int)FAPassStage::VIOLATION] += stage_timer.lap();
    if (analyze_again) {
      record_fa_event(FAPassStage::VIOLATION, analyze_again, ess0, css0, viol0);
        if (getenv("PYC_DBG_STAGEDELTA"))
          fprintf(stderr, "STAGEDELTA p=%d VIOLATION    returned=%d d_ess=%d d_css=%d viol=%d\n", analysis_pass,
                analyze_again, fa->all_entry_sets.n - census.stage_aes0, fa->all_creation_sets.n - census.stage_acs0, fa->type_violations.set_count());
      ++fa->stage_progress_count[(int)FAPassStage::VIOLATION];
    }
  }
  log(LOG_SPLITTING, "split_for_violations %d\n", analyze_again);
  // 6) precision: per-receiver-CS method contours for
  // clone_methods_per_cs classes (ifa/issues/045). Only when stages 1-5
  // all found nothing this pass (the cascade gate), so it cannot perturb
  // their trajectories within a pass.
  // The stage IS starved on plcfrs/rdb/sudoku5 -- TYPE_CONFLUENCE fires
  // every pass there, so `!analyze_again` is never true and this never
  // runs. PYC_RECVFAN=2 used to lift the gate for that reason and was
  // removed 2026-09-07 (see the note at split_for_per_cs_method_receivers):
  // lifting a cascade gate to let an ARBITRARY fan run earlier answers
  // starvation with more splitting rather than with a demand test. The
  // starvation is real and still open; the answer has to be a reason this
  // stage may act, not permission to act without one.
  // ifa/156 PROBE (PYC_DBG_CASCADE, was PYC_DBG_QUIESCE): how often do
  // stages 1-5 all find nothing, so that the cascade gate stages 6+ sit
  // behind is open? (It is not quiescence: the types are converged on every
  // pass, ifa/157.)
  if (getenv("PYC_DBG_CASCADE"))
    fprintf(stderr, "[cascade] p=%d idle=%d\n", analysis_pass, analyze_again ? 0 : 1);
  if (!analyze_again) {
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
      census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    cur_split_stage = (int)FAPassStage::PER_CS_RECEIVER;
    analyze_again = split_for_per_cs_method_receivers() || analyze_again;
    fa->stage_time[(int)FAPassStage::PER_CS_RECEIVER] += stage_timer.lap();
    if (analyze_again) {
      record_fa_event(FAPassStage::PER_CS_RECEIVER, analyze_again, ess0, css0, viol0);
        if (getenv("PYC_DBG_STAGEDELTA"))
          fprintf(stderr, "STAGEDELTA p=%d PER_CS_RECEIVER returned=%d d_ess=%d d_css=%d viol=%d\n", analysis_pass,
                analyze_again, fa->all_entry_sets.n - census.stage_aes0, fa->all_creation_sets.n - census.stage_acs0, fa->type_violations.set_count());
      ++fa->stage_progress_count[(int)FAPassStage::PER_CS_RECEIVER];
    }
  }
  log(LOG_SPLITTING, "split_for_per_cs_method_receivers %d\n", analyze_again);
  // 7) was CSM_ELEMENT_CS (ifa/075, PYC_CSM=2): an element-CS
  // container-method fan that never ran on the default path, and forced on
  // took errors 0 -> 9 (ifa/157). Deleted (ifa/146); its enum slot stays.
  // 8) CS_DEF_PARTITION (Route 4) moved to Stage 3's slot above (ifa/196).
  // ifa/151: the LAST rung, and only when every stage above found nothing.
  // A constant split answers a violation the type ladder cannot; running it
  // while the ladder is still acting splits on violations the ladder is
  // about to resolve -- measured on `g(a, k)` called with int and float `a`:
  // pass 0's `{int64, float64}` product is a BOXING violation that
  // TYPE_CONFLUENCE removes one pass later, and answering it with constants
  // fanned `g` per literal (4 contours -> 6 where 2 suffice).
  if (!analyze_again) {
    ess0 = fa->ess.n, css0 = fa->css.n, viol0 = fa->type_violations.set_count();
    census.stage_aes0 = fa->all_entry_sets.n, census.stage_acs0 = fa->all_creation_sets.n;
    cur_split_stage = (int)FAPassStage::CONST_DEMAND;
    int cd = split_for_constant_demand();
    fa->stage_time[(int)FAPassStage::CONST_DEMAND] += stage_timer.lap();
    if (cd) {
      record_fa_event(FAPassStage::CONST_DEMAND, cd, ess0, css0, viol0);
      if (getenv("PYC_DBG_STAGEDELTA"))
        fprintf(stderr, "STAGEDELTA p=%d CONST_DEMAND returned=%d d_ess=%d d_css=%d viol=%d\n", analysis_pass, cd,
                fa->ess.n - ess0, fa->css.n - css0, fa->type_violations.set_count());
      ++fa->stage_progress_count[(int)FAPassStage::CONST_DEMAND];
    }
    analyze_again = cd || analyze_again;
  }
  // ifa/170: retire contours whose distinction has evaporated -- last, on a
  // pass where no stage acted. A split made as a MEANS (the setter stage
  // splitting `__new__` so two Boxes get two creation points, a call-site
  // split for route 4) leaves two contours whose state is identical until
  // its follow-up CreationSet split lands; run first, this merge undid
  // tests/splitter_setter.py's split every second pass, forever. On a quiet
  // pass every follow-up has happened, so contours still identical then
  // have nothing between them.
  if (!analyze_again) analyze_again = merge_equivalent_entry_sets();
  if (!analyze_again) analyze_again = merge_equivalent_creation_sets();
  // ifa/issues/074: back to "no stage running". Without this, every
  // contour/CreationSet the NEXT pass's flow creates was attributed to
  // whichever stage happened to run last -- which is what made the
  // per-stage `reuse` column read in the thousands for stages that
  // re-bind nothing (CSM_ELEMENT_CS's reuse=2280 on rubik was flow).
  cur_split_stage = -1;
  // ifa/148: DOES THE LOOP STOP AT A FIXED POINT? `analyze_again` means "a
  // stage acted", and the loop ends on the first pass where none did. That
  // is a fixed point only if another pass would derive the same types.
  // PYC_TYPEMOVE kept the loop running while every live contour's
  // positional formal types still moved (mode 1 asked before route 4, which
  // also gated route 4, CONST_DEMAND and the ifa/170 merges; mode 2 asked
  // here, after every stage). It was built for `tests/tuple_compare.py`
  // stopping on a plateau with 4 warnings, measured with PYC_NOOPSPLIT, since
  // deleted. Retaken on 2026-10-15 from one binary (sweeps
  // check__PYC_TYPEMOVE_{1,2}__93084d1d+db3ef0c6 against
  // check__default__93084d1d+7369cc63): contours, warnings and verdicts
  // identical on every program; mode 2 adds exactly one pass after the last
  // split, on which nothing moves, for +6.7% compile time. The loop already
  // stops at a fixed point, so the lever was deleted (ifa/146) and the test
  // kept as a probe: IFA_DBG_TYPEMOVE prints, per pass, whether the formal
  // types moved since the previous one. It does not change `analyze_again`.
  if (getenv("IFA_DBG_TYPEMOVE") || getenv("IFA_DBG_TYPEWHAT")) (void)formal_types_moved(analyze_again);
  return analyze_again;
}

// ifa/issues/111 M1: how much of the program does a pass's splitting
// actually invalidate?
//
// Selective invalidation is only worth building if the answer is
// "a small fraction". The soundness rule it would rest on (see the
// issue) is: a split ES's AVars must reset to bottom, because a split
// REFINES and the intra-pass fixed point only ever GROWS -- so must
// everything transitively reachable via `forward`, since a value
// derived from the old, wider one would never shrink. Everything else
// has unchanged inputs and could be preserved.
//
// So the closure measured here IS the set the fix would have to clear.
// Seed: contours this pass split. `clear_splits()` zeroes es->split /
// cs->split at the top of run_split_stages, and splitting sets them,
// so immediately after it returns those marks are exactly this pass's
// changes -- no new bookkeeping.
//
// Probe only: walks the graph, prints, changes nothing. Enable with
// IFA_DBG_CLOSURE=1.
static void probe_invalidation_closure() {
  const bool dbg = getenv("IFA_DBG_CLOSURE") != nullptr;
  if (!dbg && !ifa_selective) return;

  // Every AVar that exists, and the seed set in one walk.
  Vec<AVar *> all, seed;
  Vec<void *> split_contours;
  for (EntrySet *es : fa->ess) if (es->split) split_contours.set_add((void *)es);
  for (CreationSet *cs : fa->css) if (cs->split) split_contours.set_add((void *)cs);
  int n_marked = split_contours.count();
  for (EntrySet *es : fa_pass_retargeted) if (es) split_contours.set_add((void *)es);
  int n_retarget = split_contours.count() - n_marked;

  auto collect = [&](Var *v) {
    for (int i = 0; i < v->avars.n; i++) {
      if (!v->avars[i].key) continue;
      AVar *av = v->avars[i].value;
      all.add(av);
      if (split_contours.set_in(av->contour)) seed.add(av);
    }
  };
  for (Sym *sy : fa->pdb->if1->allsyms) if (sy->var) collect(sy->var);
  for (Fun *f : fa->pdb->funs) for (Var *v : f->fa_all_Vars) collect(v);
  // A split CreationSet's own field AVars live on the CS, not on a Var.
  for (CreationSet *cs : fa->css) if (cs->split)
    for (AVar *av : cs->vars) if (av) seed.add(av);

  // Forward closure: BFS over av->forward, the same graph
  // flow_var_to_var maintains for every value flow (including edge
  // args/rets). Intact here because clear_avar has not run yet.
  Vec<AVar *> reached, work;
  for (AVar *av : seed) if (reached.set_add(av)) work.add(av);
  int head = 0;
  while (head < work.n) {
    AVar *av = work.v[head++];
    for (AVar *nx : av->forward) if (nx && reached.set_add(nx)) work.add(nx);
  }

  int n_all = all.n, n_seed = seed.n, n_closure = reached.count();
  if (dbg)
    fprintf(stderr, "CLOSURE pass=%d marked=%d retargeted=%d seed_avars=%d closure=%d all=%d pct=%d\n",
            analysis_pass, n_marked, n_retarget, n_seed, n_closure, n_all,
            n_all ? (int)((double)n_closure * 100.0 / (double)n_all) : 0);

  // Hand the closure to the next pass. `reached` is a set-Vec, so copy
  // the dense members out.
  fa_invalidate_avars.clear();
  for (AVar *av : reached) if (av) fa_invalidate_avars.add(av);
  fa_selective_armed = true;
}





[[nodiscard]] static int extend_analysis() {
  int analyze_again = 0;
  if (settle_pass_pending) {
    // This is the settling pass: it analyzed the last splits. Done.
    settle_pass_pending = false;
    ++analysis_pass;
    dbg_log_from_pass();
    return 0;
  }
  extend_timer.restart();
  // Issue 033: the stall guard is STICKY. pass_limit_hit is set by
  // the stall guard and the pass cap below; without this entry
  // check it only zeroed the current pass's continue vote -- the
  // stages had already run and split by the time the guard was
  // consulted. So whenever the frontend's reanalyze() callback
  // kept the outer loop alive, every subsequent pass split again,
  // with the guard "firing" after the fact each time: unbounded
  // contour growth with no cap at all, since the pass-limit check
  // was gated on analyze_again, which the guard had just zeroed
  // (observed on bh under the issue033-stage-c branch: 73+
  // non-improving passes, ess 492 -> 2317, until an external
  // timeout). Once the guard fires, the splitter stays suppressed.
  // It re-arms only when a reanalyze-driven pass genuinely improves
  // the violation count below its best (annotator progress can
  // legitimately unblock refinement; strict improvement bounds the
  // number of re-arms by the violation count itself) or resolves
  // ALL violations (fysphun's shape: the guard fires on the
  // plateau, the coercion annotator then clears every residual
  // violation, and the splitter safely resumes pure precision
  // splitting -- zero-violation passes never advance the stall
  // counter, so this cannot be the runaway; the hard pass cap
  // below still bounds pathological re-arm cycles).
  // Only the flag is cleared here: best_violations/stall_passes are
  // left to the tail bookkeeping below, which sees the same improved
  // count and resets them exactly as it would have pre-guard -- so
  // re-armed stall counting is identical to the never-fired case.
  if (fa->pass_limit_hit) {
    int v = fa->type_violations.set_count();
    if (analysis_pass <= fa->pass_limit && (v == 0 || v < fa->best_violations)) {
      fa->pass_limit_hit = false;
      log(LOG_SPLITTING, "STALL GUARD re-armed at pass %d: %d violations\n", analysis_pass, v);
    }
  }
  stable_route_moved = false;
  if (!fa->pass_limit_hit) analyze_again = run_split_stages();
  const bool split_this_pass = analyze_again != 0 || stable_route_moved;
  probe_invalidation_closure();  // ifa/issues/111 M1 (IFA_DBG_CLOSURE)
  extend_timer.stop();
  if (analyze_again) {
    // Divergence (stall) guard. Split decisions are not idempotent
    // across passes, so some inputs never reach a fixed point: ess
    // and violation counts oscillate while per-pass cost grows
    // superlinearly, making pass_limit unreachable in wall time
    // (issue 025 compile timeouts). Splitting exists to resolve
    // violations; if the count hasn't improved on its best in
    // stall_limit consecutive passes, treat further splitting as
    // divergence and stop. Zero-violation passes (pure precision
    // splitting) don't advance the stall counter.
    //
    // Dup-aware (043 shape C, see IFA_STALL_LIMIT's note): only
    // passes that RE-DERIVED split decisions (per-pass ledger dup
    // counters -- oscillation) advance the stall counter; a
    // non-improving pass of purely FIRST-TIME splits is structural
    // descent (a contour chain exposing one new confluence per
    // pass) and gets the looser IFA_NONIMPROVE_LIMIT instead.
    // Observed shape: a recursive function iterating nested lists
    // needs ~14 dup-free passes (its iterator method chain splits
    // one link per pass) while its single boxing violation waits on
    // the last link -- the unconditional counter stopped it at 8
    // with the violation stranded.
    int v = fa->type_violations.set_count();
    // Issue 074 Stage 1: did this pass add any new contours? Productive
    // precision splitting grows ess/css; a re-deriving pass that grows
    // neither is pure issue-033 non-idempotent churn.
    bool grew = fa->ess.n != fa->prev_ess_n || fa->css.n != fa->prev_css_n;
    fa->prev_ess_n = fa->ess.n;
    fa->prev_css_n = fa->css.n;
    // pyc issues/225: a violation count is a measure over the code the
    // analysis has reached, so it compares only across passes over the same
    // code. A split that makes a function reachable for the FIRST time
    // brings that function's violations with it: the next wave, not a
    // regression. ast's visitor reaches 66 new functions at pass 11 (726 ->
    // 809, violations 3 -> 1054) and 2 more at pass 39. Measured from the
    // pass-7 best of 3, every later pass was "non-improving" and the guard
    // stopped at pass 51 with 31 violations; the run converges to 0 at pass
    // 59. So the baseline restarts when the reached set gains a function.
    // Bounded: each restart needs a function never reached before.
    {
      int fresh = 0;
      for (EntrySet *e : fa->ess)
        if (e && e->fun && stall_reached_funs.set_add(e->fun)) fresh++;
      if (fresh && analysis_pass > 0) {
        fa->best_violations = INT_MAX;
        fa->stall_passes = 0;
        fa->nonimprove_passes = 0;
        log(LOG_SPLITTING, "STALL GUARD baseline restarted at pass %d: %d functions reached for the first time\n",
            analysis_pass, fresh);
      }
    }
    if (v > 0) {
      fa->zero_viol_stall_passes = 0;
      if (v < fa->best_violations) {
        fa->best_violations = v;
        fa->stall_passes = 0;
        fa->nonimprove_passes = 0;
      } else {
        bool rederived = fa->rederive_churn > 0;
        // ifa/issues/055 experiment B (PYC_STALL_REANALYZE): a pass the
        // FRONTEND asked for is expected to look worse -- field
        // promotion exposes fields, which exposes type flow, and the
        // violation count rises before it falls (measured 44 -> 325 ->
        // 52 on the plcfrs repro). Counting that as non-improvement
        // stops the analysis while the repair is still progressing.
        static int stall_reanalyze = -1;
        if (stall_reanalyze < 0)
          stall_reanalyze = getenv("PYC_STALL_REANALYZE") ? atoi(getenv("PYC_STALL_REANALYZE")) : 0;
        // ifa/152: ditto for a pass following a BACKTRACK nomination -- the
        // split it made is still settling, so a worse count here is the
        // expected transient and not divergence.
        // While the count has not moved, a pass is still settling only if it
        // nominated something not nominated earlier on this plateau.
        bool bt_settling = bt_noms_last_pass > 0;
        if (bt_settling && v == bt_noms_prev_v) {
          bool fresh_nom = false;
          for (CreationSet *c : bt_noms_set_this)
            if (c && !bt_noms_plateau.set_in(c)) { fresh_nom = true; break; }
          if (!fresh_nom) bt_settling = false;
        }
        if (!(stall_reanalyze && fa->last_pass_reanalyze) && !bt_settling) {
          if (rederived) ++fa->stall_passes;
          ++fa->nonimprove_passes;
        }
        if (fa->stall_passes >= fa->stall_limit || fa->nonimprove_passes >= fa->nonimprove_limit) {
          fa->pass_limit_hit = true;
          log(LOG_SPLITTING,
              "STALL LIMIT reached at pass %d, %d violations (best %d): %d re-deriving (limit %d), "
              "%d non-improving (limit %d); stopping\n",
              analysis_pass, v, fa->best_violations, fa->stall_passes, fa->stall_limit, fa->nonimprove_passes,
              fa->nonimprove_limit);
          analyze_again = 0;
        }
      }
    } else {
      // v == 0: types have converged. A pass that RE-DERIVED a split
      // (dup>0) yet added no new contours is non-idempotent churn, not
      // productive precision splitting -- the v>0 guard above skips it
      // (`if (v > 0)`), so pygmy et al. run to the hard cap. Bound it
      // with the same stall_limit; a genuinely productive zero-violation
      // pass grows ess/css (or splits dup-free) and resets the counter.
      bool rederived = fa->rederive_churn > 0;
      if (rederived && !grew) {
        if (++fa->zero_viol_stall_passes >= fa->stall_limit) {
          fa->pass_limit_hit = true;
          analyze_again = 0;
          log(LOG_SPLITTING, "ZERO-VIOL STALL at pass %d: %d re-deriving no-growth passes (limit %d); stopping\n",
              analysis_pass, fa->zero_viol_stall_passes, fa->stall_limit);
        }
      } else
        fa->zero_viol_stall_passes = 0;
    }
  }
  if (analysis_pass > fa->pass_limit) {
    // We've hit the configured pass cap: force termination, surface
    // the trip on LOG_SPLITTING, and flag it on FA so the frontend
    // can distinguish a converged type_violations set from this
    // mid-iteration snapshot. The existing violations stay in
    // type_violations — callers iterating them get the snapshot, but
    // they can check fa->pass_limit_hit to know they're holding
    // partial results. Unconditional (issue 033): this was gated on
    // analyze_again, which the stall guard zeroes when it fires, so
    // the cap was unreachable exactly when the loop was running away
    // via reanalyze()-driven passes.
    if (!fa->pass_limit_hit)
      log(LOG_SPLITTING, "PASS LIMIT %d reached at pass %d, %d violations remain (mid-iteration)\n",
          fa->pass_limit, analysis_pass, fa->type_violations.set_count());
    fa->pass_limit_hit = true;
    analyze_again = 0;
  }
  // NOTE (ifa/issues/098): the per-pass reset used to live here, gated
  // on `analyze_again`. That made it conditional on the SPLITTER having
  // work to do, so a pass the frontend requested through
  // IFACallbacks::reanalyze() (pyc's field promotion) ran on top of the
  // previous pass's fully populated flow state. analyze_to_convergence
  // now clears before every pass instead, which is also the only place
  // that can do it without wiping the converged results the caller
  // needs when this returns 0.
  if (split_this_pass && !analyze_again) {
    // A guard stopped the analysis after this pass split, or all it did was
    // move calls to contours they had before: settle first.
    settle_pass_pending = true;
    analyze_again = 1;
  }
  pass_timer.stop();
  ++analysis_pass;
  dbg_log_from_pass();
  // ifa/issues/112: COARSE per-pass trace of FA's computed state, for
  // locating the FIRST divergence between two runs.
  //
  // An id-based hash is useless as an aggregate verdict -- ids are
  // creation-order counters, so everything downstream of a divergence
  // looks different whether or not it is. But it is exactly right for a
  // chronological trace: UP TO the first divergence, every counter has
  // handed out the same numbers to the same objects, so the first
  // differing line IS the divergence rather than its wake. Diff two
  // runs' traces and take the first differing record.
  //
  // Reads only -- v->avars.get-style traversal via form_AVarMapElem and
  // no make_AVar, because minting an AVar here would shift the very
  // counters under test (cf. ifa/041, where the -v dump mutated the
  // analysis it measured).
  static int dbg_fatrace = -1;
  if (dbg_fatrace < 0) dbg_fatrace = getenv("IFA_DBG_FATRACE") ? 1 : 0;
  if (dbg_fatrace) {
    char lbl[64];
    snprintf(lbl, sizeof(lbl), "pass-%d", analysis_pass);
    dbg_trace_fa_state(lbl);
  }
  if (0) {
    Vec<AVar *> avs;
    for (Fun *f : fa->funs) if (f)
      for (Var *v : f->fa_all_Vars) if (v)
        form_AVarMapElem(x, v->avars) if (x->value) avs.add(x->value);
    for (CreationSet *cs : fa->css) if (cs)
      for (AVar *iv : cs->vars) if (iv) avs.add(iv);
    if (avs.n > 1) qsort_by_id(avs);
    unsigned long h = 1469598103934665603UL;
#define FAMIX(x) (h = (h ^ (unsigned long)(x)) * 1099511628211UL)
    for (AVar *av : avs) {
      FAMIX(av->id);
      if (av->out) {
        Vec<int> ids;
        for (CreationSet *c : *av->out) if (c) ids.add(c->id);
        if (ids.n > 1) qsort(ids.v, ids.n, sizeof(ids[0]), [](const void *a, const void *b) {
          int x = *(const int *)a, y = *(const int *)b; return (x > y) - (x < y);
        });
        for (int i : ids) FAMIX(i);
      }
      FAMIX(0x9e3779b9UL);
    }
#undef FAMIX
    fprintf(stderr, "FATRACE pass=%d navars=%d ess=%d css=%d h=%lx\n", analysis_pass, avs.n, fa->ess.n, fa->css.n, h);
  }
  {
    extern void dbg_trace_avar(cchar *where);
    char buf[64];
    snprintf(buf, sizeof(buf), "fa-pass-%d", analysis_pass);
    dbg_trace_avar(buf);
  }
  if (ifa_verbose) {
    double flow = pass_timer.time - extend_timer.time - match_timer.time;
    printf(
        "PASS %d COMPLETE: %f seconds, %f flow (%d%%), %f match (%d%%), %f "
        "extend (%d%%), %d ess, %d css, %d violations, %d dup_splits, %d cs_dups, "
        "%ld dirty/%ld examined avars, %d runs\n",
        analysis_pass, pass_timer.time, flow, (int)(flow * 100.0 / pass_timer.time), match_timer.time,
        (int)(match_timer.time * 100.0 / pass_timer.time), extend_timer.time,
        (int)(extend_timer.time * 100.0 / pass_timer.time), fa->ess.n, fa->css.n,
        fa->type_violations.set_count(), fa->dup_split_attempts, fa->cs_dup_split_attempts, fa->dirty_avar_count,
        fa->examined_avar_count, pass_runs);
  }
  pass_runs = 0;
  // Per-pass violation histogram: totals by kind, then the most frequent
  // (kind, function, variable) groups. Names are for reading only; the
  // groups are diagnostic, never analysis keys.
  if (getenv("IFA_DBG_VIOLHIST")) {
    int by_kind[16] = {0};
    std::map<std::string, int> groups;
    for (ATypeViolation *v : fa->type_violations) if (v) {
      int k = (int)v->kind;
      if (k >= 0 && k < 16) by_kind[k]++;
      AVar *a = v->av;
      cchar *fn = (a && a->contour_is_entry_set && ((EntrySet *)a->contour)->fun &&
                   ((EntrySet *)a->contour)->fun->sym && ((EntrySet *)a->contour)->fun->sym->name)
                      ? ((EntrySet *)a->contour)->fun->sym->name
                      : "(cs)";
      cchar *vn = (a && a->var && a->var->sym && a->var->sym->name) ? a->var->sym->name : "(anon)";
      char key[256];
      snprintf(key, sizeof(key), "k%d %s:%s", k, fn, vn);
      groups[key]++;
    }
    fprintf(stderr, "VIOLHIST pass=%d kinds:", analysis_pass);
    for (int k = 0; k < 16; k++) if (by_kind[k]) fprintf(stderr, " k%d=%d", k, by_kind[k]);
    fprintf(stderr, "\n");
    std::vector<std::pair<int, std::string>> top;
    for (auto &g : groups) top.push_back({-g.second, g.first});
    std::sort(top.begin(), top.end());
    for (size_t i = 0; i < top.size() && i < 15; i++)
      fprintf(stderr, "VIOLHIST pass=%d  %6d %s\n", analysis_pass, -top[i].first, top[i].second.c_str());
    std::map<Fun *, int> per_fun;
    for (EntrySet *es : fa->ess) if (es && es->fun) per_fun[es->fun]++;
    std::vector<std::pair<int, Fun *>> tf;
    for (auto &g : per_fun) tf.push_back({-g.second, g.first});
    std::sort(tf.begin(), tf.end(), [](auto &a, auto &b) { return a.first < b.first || (a.first == b.first && a.second->sym->id < b.second->sym->id); });
    for (size_t i = 0; i < tf.size() && i < 12; i++)
      fprintf(stderr, "ESHIST pass=%d  %5d %s#%d\n", analysis_pass, -tf[i].first,
              tf[i].second->sym && tf[i].second->sym->name ? tf[i].second->sym->name : "?", tf[i].second->sym->id);
    // The top function's contours, by (receiver CSs, key) signature.
    if (tf.size()) {
      Fun *top_fun = tf[0].second;
      std::map<std::string, int> sigs;
      for (EntrySet *es : fa->ess) if (es && es->fun == top_fun) {
        std::string sig;
        for (MPosition *p : top_fun->positional_arg_positions) {
          AVar *av = es->args.get(p);
          sig += "[";
          if (av && av->out && av->out->sorted.n > 4) {
            int a64 = 0, lst = 0;
            for (CreationSet *c : av->out->sorted) if (c) { if (c->static_arity >= 20) a64++; if (c->no_static_arity) lst++; }
            char b[96];
            snprintf(b, sizeof(b), "%d CSs (%d arity>=20, %d list-layout)", av->out->sorted.n, a64, lst);
            sig += b;
          } else if (av && av->out)
            for (CreationSet *c : av->out->sorted) if (c) {
              char b[96];
              snprintf(b, sizeof(b), "%s%s#%d/a%d%s ", c->sym && c->sym->name ? c->sym->name : "?",
                       c->sym && c->sym->constant ? c->sym->constant : "", c->id, c->static_arity,
                       c->no_static_arity ? "L" : "");
              sig += b;
            }
          sig += "]";
        }
        sigs[sig]++;
      }
      std::vector<std::pair<int, std::string>> ts;
      for (auto &g : sigs) ts.push_back({-g.second, g.first});
      std::sort(ts.begin(), ts.end());
      // Which (callee, caller function : actual variable) hand a >10-CS
      // union to a positional formal?
      std::map<std::string, int> feeders;
      for (EntrySet *es : fa->ess) if (es && es->fun)
        for (AEdge *e : es->edges) if (e && e->from && e->from->fun)
          form_MPositionAVar(x, e->args) {
            AVar *a = x->value;
            if (!a || !a->out || a->out->sorted.n <= 10) continue;
            char b[256];
            snprintf(b, sizeof(b), "%s <- %s:%s (%d CSs)", es->fun->sym->name ? es->fun->sym->name : "?",
                     e->from->fun->sym->name ? e->from->fun->sym->name : "?",
                     a->var && a->var->sym && a->var->sym->name ? a->var->sym->name : "(anon)", a->out->sorted.n);
            feeders[b]++;
          }
      std::vector<std::pair<int, std::string>> fd;
      for (auto &g : feeders) fd.push_back({-g.second, g.first});
      std::sort(fd.begin(), fd.end());
      for (size_t i = 0; i < fd.size() && i < 30; i++)
        fprintf(stderr, "FEED pass=%d  %5d %s\n", analysis_pass, -fd[i].first, fd[i].second.c_str());
      // ifa/185 step 1: the containers whose element channel carries the
      // widest union, with how many creation points share each one. Reads
      // only (avars.get, no unique_AVar), so it cannot perturb the run.
      {
        std::vector<std::tuple<int, int, CreationSet *>> wide;
        for (CreationSet *c : fa->css) if (c && c->sym && c->sym->element && c->sym->element->var) {
          AVar *ev = c->sym->element->var->avars.get(c);
          if (!ev || !ev->out || ev->out->sorted.n < 3) continue;
          wide.push_back({-ev->out->sorted.n, c->id, c});
        }
        std::sort(wide.begin(), wide.end());
        for (size_t i = 0; i < wide.size() && i < 12; i++) {
          CreationSet *c = std::get<2>(wide[i]);
          fprintf(stderr, "WIDEELEM pass=%d cs=%d sym=%s defs=%d elem_css=%d\n", analysis_pass, c->id,
                  c->sym->name ? c->sym->name : "?", c->defs.n, -std::get<0>(wide[i]));
        }
      }
      // ifa/185 step 1: is there a TYPE partition to split on? For every
      // contour whose first positional formal holds a >4-CS union, count
      // its in-edges (self-recursive = the caller runs the same function)
      // and the distinct converged types those edges' actuals carry at that
      // formal. One distinct type over many edges means no type split can
      // separate them; many distinct types means one could.
      struct EdgeAgg { int es = 0, edges = 0, rec = 0, same_as_formal = 0, single_cs = 0; std::set<AType *> types; };
      std::map<std::string, EdgeAgg> eagg;
      for (EntrySet *es : fa->ess) if (es && es->fun && es->fun->positional_arg_positions.n) {
        MPosition *p0 = es->fun->positional_arg_positions[es->fun->positional_arg_positions.n > 1 ? 1 : 0];
        AVar *fav = es->args.get(p0);
        if (!fav || !fav->out || fav->out->sorted.n <= 4) continue;
        char b[160];
        snprintf(b, sizeof(b), "%s#%d", es->fun->sym->name ? es->fun->sym->name : "?", es->fun->sym->id);
        EdgeAgg &g = eagg[b];
        g.es++;
        for (AEdge *e : es->edges) if (e) {
          g.edges++;
          if (e->from && e->from->fun == es->fun) { g.rec++; continue; }
          AVar *a = e->args.get(p0);
          if (!a || !a->out) continue;
          g.types.insert(a->out);
          if (a->out == fav->out) g.same_as_formal++;
          if (a->out->sorted.n == 1) g.single_cs++;
        }
      }
      for (auto &g : eagg)
        fprintf(stderr, "EDGEPART pass=%d %s es=%d edges=%d rec=%d nonrec_distinct_types=%zu nonrec_same_as_formal=%d nonrec_single_cs=%d\n",
                analysis_pass, g.first.c_str(), g.second.es, g.second.edges, g.second.rec, g.second.types.size(),
                g.second.same_as_formal, g.second.single_cs);
      fprintf(stderr, "ESSIG pass=%d distinct=%zu\n", analysis_pass, ts.size());
      for (size_t i = 0; i < ts.size() && i < 25; i++)
        fprintf(stderr, "ESSIG pass=%d  %4d %s\n", analysis_pass, -ts[i].first, ts[i].second.substr(0, 300).c_str());
    }
  }
  // ifa/111 probe. The census counters are reset once per analysis
  // (initialize), so they are RUNNING TOTALS; this prints the per-pass
  // difference as edges/sends/es_constraints and the totals as cum_*. Until
  // 2026-10-17 it printed the totals under the per-pass names, and 111's
  // "per-pass work grows 48x" was read off them.
  if (getenv("PYC_DBG_WORK")) {
    static long prev_e = 0, prev_s = 0, prev_c = 0;
    if (census.work_edges < prev_e) prev_e = prev_s = prev_c = 0;  // a new analysis
    fprintf(stderr, "WORK pass=%d edges=%ld sends=%ld es_constraints=%ld pass_time=%f cum_edges=%ld cum_sends=%ld cum_rounds=%ld\n",
            analysis_pass, census.work_edges - prev_e, census.work_sends - prev_s, census.work_escons - prev_c,
            pass_timer.time, census.work_edges, census.work_sends, fa_rounds_total());
    prev_e = census.work_edges, prev_s = census.work_sends, prev_c = census.work_escons;
  }
  if (write_code_exit == analysis_pass) {
    if1_simple_dead_code_elimination(fa->pdb->if1);
    ifa_code("if1");
    exit(1);
  }
  match_timer.accumulate();
  extend_timer.accumulate();
  pass_timer.accumulate();
  log(LOG_SPLITTING, "======== pass %d ========\n", analysis_pass);
  if (!analyze_again && ifa_verbose) {
    double flow = pass_timer.accumulator[0] - extend_timer.accumulator[0] - match_timer.accumulator[0];
    printf(
        "COMPLETE: %f seconds, %f flow (%d%%), %f match (%d%%) cached (%d%%), "
        "%f extend (%d%%)\n",
        pass_timer.accumulator[0], flow, (int)(flow * 100.0 / pass_timer.accumulator[0]), match_timer.accumulator[0],
        (int)(match_timer.accumulator[0] * 100.0 / pass_timer.accumulator[0]),
        (int)(((double)pattern_match_hits / (double)pattern_match_complete) * 100.0), extend_timer.accumulator[0],
        (int)(extend_timer.accumulator[0] * 100.0 / pass_timer.accumulator[0]));
    // Issue 033 M0: per-stage breakdown of the extend cost above,
    // and how many passes each stage was the one to report
    // progress (first-stage-wins truncation point -- see S5 M2).
    double stage_total = 0;
    for (int i = 0; i < FA::kNumFAPassStages; i++) stage_total += fa->stage_time[i];
    printf("  stage breakdown (of %f extend seconds):\n", stage_total);
    for (int i = 0; i < FA::kNumFAPassStages; i++) {
      if (fa->stage_time[i] == 0 && fa->stage_progress_count[i] == 0) continue;
      printf("    %-22s %f s (%d%%), progress on %ld pass%s\n", fa_pass_stage_name((FAPassStage)i),
             fa->stage_time[i], stage_total > 0 ? (int)(fa->stage_time[i] * 100.0 / stage_total) : 0,
             fa->stage_progress_count[i], fa->stage_progress_count[i] == 1 ? "" : "es");
    }
  }
  // ifa/152: roll the per-pass nomination counter over. `extend_analysis`
  // runs exactly once per pass, so this is the one place that sees each pass
  // boundary.
  bt_noms_last_pass = bt_noms_this_pass;
  bt_noms_this_pass = 0;
  {
    int vnow = fa->type_violations.set_count();
    if (vnow != bt_noms_prev_v) bt_noms_plateau.clear();
    for (CreationSet *c : bt_noms_set_this)
      if (c) bt_noms_plateau.set_add(c);
    bt_noms_prev_v = vnow;
  }
  bt_noms_set_last.move(bt_noms_set_this);
  bt_noms_set_this.clear();
  return analyze_again;
}

// Issue 029 step 1: identify AVars that participate in a
// polymorphic confluence and propagate the marker backward
// through producer flow edges.
//
// An AVar is a "confluence" iff its `out` contains
// CreationSets from 2+ distinct non-nil metatypes.  Single-
// metatype AVars (even with multiple CSs of the same class)
// stay monomorphic; nil-only or T+nil stay monomorphic
// (nil = NULL pointer, encoded by absence).
//
// Propagation: once an AVar A is marked, every AVar B with
// B in A->backward (i.e. B flows to A) is also marked.
// Rationale: B's producer must materialize a value
// compatible with A's fat representation, so B carries the
// fat-ness backward to the materialization point.
// Terminates because the bit is monotone: each AVar gets
// marked at most once.
//
// Step 1 (this commit) only computes the bit and exposes
// it via `PYC_DEBUG_FAT=1`.  Codegen consumption lands in
// later steps.
// Distinct non-nil meta-types seen across all AVars of a
// single Var.  Per-AVar may be monomorphic (FA splits
// aggressively), but the Var's storage representation must
// be wide enough to cover the union seen by every ES that
// references it — that's where polymorphism lands at the
// codegen layer.  Uses `cs->type` (the CS's grouping type
// — e.g. `bool` for both True/False, the class for an
// instance) rather than `cs->sym` (which would split bool
// CSs into True+False, ints into per-value constants, etc.
// — those aren't polymorphism for dispatch).
// Map a CS to its grouping type for dispatch purposes.
// - Class instances: cs->sym is the class.  Use it.
// - Value-type constants (sym_true, sym_false, int
//   literals): cs->sym is the constant Sym; the actual
//   class is `cs->sym->type` (e.g. sym_bool).  Walk one
//   level up so True+False group as bool, 5+7 group as
//   int, etc.  Otherwise the grouping would treat every
//   distinct constant value as its own type and we'd see
//   spurious confluences everywhere.
static Sym *cs_group_type(CreationSet *cs) {
  if (!cs || !cs->sym) return nullptr;
  Sym *s = cs->sym;
  if (s->is_constant && s->type) s = s->type;
  return s;
}

static int distinct_nonnil_metatypes(Var *v) {
  Vec<Sym *> seen;
  form_AVarMapElem(x, v->avars) {
    AVar *av = x->value;
    if (!av || !av->out) continue;
    for (CreationSet *cs : av->out->sorted) {
      Sym *g = cs_group_type(cs);
      if (!g) continue;
      if (g == sym_nil_type) continue;
      seen.set_add(g);
    }
  }
  return seen.n;
}

static void mark_fat_avars() {
  // Collect initial confluence AVars.
  Vec<AVar *> worklist;
  int n_total = 0;
  int n_initial = 0;
  int n_var_total = 0;
  int n_var_initial = 0;
  for (Fun *f : fa->funs) {
    for (Var *v : f->fa_all_Vars) {
      n_var_total++;
      // Count total AVars for reporting.
      form_AVarMapElem(x, v->avars) {
        if (x->value) n_total++;
      }
      if (distinct_nonnil_metatypes(v) > 1) {
        n_var_initial++;
        form_AVarMapElem(x, v->avars) {
          AVar *av = x->value;
          if (av && !av->needs_fat) {
            av->needs_fat = 1;
            worklist.add(av);
            n_initial++;
          }
        }
      }
    }
  }
  // Backward propagation: a producer that flows into a fat
  // AVar must also be fat (it materializes the fat value).
  while (worklist.n) {
    AVar *a = worklist.pop();
    for (AVar *b : a->backward) {
      if (b && !b->needs_fat) {
        b->needs_fat = 1;
        worklist.add(b);
      }
    }
  }
  if (getenv("PYC_DEBUG_FAT_ALL")) {
    // Dump every Var's union of grouping types.  Lets us
    // see WHY a Var was or wasn't classified as fat.
    for (Fun *f : fa->funs) {
      for (Var *v : f->fa_all_Vars) {
        Vec<Sym *> seen;
        form_AVarMapElem(x, v->avars) {
          AVar *av = x->value;
          if (!av || !av->out) continue;
          for (CreationSet *cs : av->out->sorted) {
            Sym *g = cs_group_type(cs);
            if (g) seen.set_add(g);
          }
        }
        if (seen.n < 1) continue;
        cchar *fname = f->sym && f->sym->name ? f->sym->name : "(anon)";
        cchar *vname = v->sym && v->sym->name ? v->sym->name : "(anon)";
        fprintf(stderr, "[all] fun=%s var=%s id=%d types={", fname, vname, v->id);
        int n = 0;
        for (Sym *s : seen) {
          if (n++) fprintf(stderr, ", ");
          fprintf(stderr, "%s", s && s->name ? s->name : "(anon)");
        }
        fprintf(stderr, "}\n");
      }
    }
  }
  if (getenv("PYC_DEBUG_FAT")) {
    int n_marked = 0;
    int n_var_marked = 0;
    for (Fun *f : fa->funs) {
      for (Var *v : f->fa_all_Vars) {
        bool v_fat = false;
        form_AVarMapElem(x, v->avars) {
          AVar *av = x->value;
          if (av && av->needs_fat) {
            n_marked++;
            v_fat = true;
          }
        }
        if (v_fat) n_var_marked++;
      }
    }
    fprintf(stderr, "[fat] %d/%d AVars marked needs_fat (initial AVars: %d)\n",
            n_marked, n_total, n_initial);
    fprintf(stderr, "[fat] %d/%d Vars marked needs_fat (initial Vars: %d)\n",
            n_var_marked, n_var_total, n_var_initial);
    // Per-fun summary of fat AVars by Var name.
    for (Fun *f : fa->funs) {
      bool any_in_fun = false;
      for (Var *v : f->fa_all_Vars) {
        bool v_fat = false;
        form_AVarMapElem(x, v->avars) {
          if (x->value && x->value->needs_fat) { v_fat = true; break; }
        }
        if (v_fat) {
          if (!any_in_fun) {
            cchar *fname = f->sym && f->sym->name ? f->sym->name : "(anon)";
            fprintf(stderr, "[fat]   fun %s:\n", fname);
            any_in_fun = true;
          }
          cchar *vname = v->sym && v->sym->name ? v->sym->name : "(anon)";
          // Print up to 4 distinct metatypes in this Var's
          // unified out.
          Vec<Sym *> seen;
          form_AVarMapElem(x, v->avars) {
            AVar *av = x->value;
            if (!av || !av->out) continue;
            for (CreationSet *cs : av->out->sorted) {
              Sym *g = cs_group_type(cs);
              if (!g) continue;
              if (g == sym_nil_type) continue;
              seen.set_add(g);
            }
          }
          fprintf(stderr, "[fat]     var %s (id %d): types {", vname, v->id);
          int n = 0;
          for (Sym *s : seen) {
            if (n++) fprintf(stderr, ", ");
            if (n > 4) { fprintf(stderr, "..."); break; }
            fprintf(stderr, "%s", s && s->name ? s->name : "(anon)");
          }
          fprintf(stderr, "}\n");
        }
      }
    }
  }
}

static void set_void_lub_types_to_void(Var *v) {
  CreationSet *s = fa->type_world.void_type->v[0];
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      AVar *av = v->avars[i].value;
      if (av->out->in(s)) av->out = fa->type_world.void_type;
    }
}

static void set_void_lub_types_to_void() { foreach_var(set_void_lub_types_to_void); }

// issues/171 #3: numeric coercion (coerce_annotate) is a permissive-only
// accommodation that CHANGES what the program prints -- an int value in a
// slot widened to float prints `1.0` where CPython prints `1`. It used to be
// silent (only PYC_DBG_NUMC showed it). Warn once per source location, after
// convergence, naming the variable and the widened type. Sorted, so the
// output does not move with pointer-hash order.
static Vec<AVar *> coerced_avars;
static void collect_coerced(Var *v) {
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      AVar *av = v->avars[i].value;
      if (av && av->num_coerce && av->out && av->out->n) coerced_avars.add(av);
    }
}

// The source-level name of a numeric basic type, for the coercion warning:
// bool is its own type (it prints `True`, not `1`), every integer width is
// `int`, every float width `float`.
static cchar *numeric_source_name(Sym *bt) {
  if (bt == sym_bool) return "bool";
  switch (bt->num_kind) {
    case IF1_NUM_KIND_UINT:
    case IF1_NUM_KIND_INT: return "int";
    case IF1_NUM_KIND_FLOAT: return "float";
    case IF1_NUM_KIND_COMPLEX: return "complex";
    default: return bt->name ? bt->name : "?";
  }
}

// "a", "a and b", "a, b and c" -- or with `conj` "or".
static void join_names(Vec<cchar *> &names, cchar *conj, char *buf, int size) {
  buf[0] = 0;
  for (int i = 0; i < names.n; i++) {
    int n = strlen(buf);
    snprintf(buf + n, size - n, "%s%s", i == 0 ? "" : i == names.n - 1 ? conj : ", ", names[i]);
  }
}

static cchar *a_or_an(cchar *w) { return strchr("aeiou", w[0]) ? "an" : "a"; }

// ifa/189: a value widened because something it reads was widened is not a
// second deviation. The coercion used to warn at every expression downstream
// of one mix -- doom's 11 int/float merges gave 271 warnings, from line 780 to
// 850 for one `textureX0`. It now warns at the ORIGIN, the AVar an unwidened
// narrower value flows into, names the lines the narrow and wide values come
// from, and counts the expressions the widening reaches from there.
//
// What a coerced AVar reads: its flow sources (`backward`) and, for a value
// computed in an EntrySet, the operands of the node that defines it. Looked
// up, never made: this runs after analysis and must not mint AVars.
static void coerce_reads(AVar *y, Vec<AVar *> &out) {
  for (AVar *x : y->backward)
    if (x && x != y) out.set_add(x);
  if (!y->contour_is_entry_set || !y->var || !y->var->def) return;
  for (Var *rv : y->var->def->rvals) {
    if (!rv) continue;
    AVar *x = rv->avars.get(y->contour);
    if (!x) x = rv->avars.get(GLOBAL_CONTOUR);
    if (x && x != y) out.set_add(x);
  }
}

// The source-level numeric kinds `x` holds, unwidened ("int", "float").
static void unwidened_kinds(AVar *x, Vec<cchar *> &kinds) {
  if (!x || x->num_coerce || !x->out) return;
  for (CreationSet *cs : x->out->sorted) {
    Sym *bt = cs && cs->sym ? to_basic_type(cs->sym->type) : nullptr;
    if (bt && bt->num_kind) kinds.set_add(numeric_source_name(bt));
  }
}

// Is `v` defined by an SSU merge -- a phi or phy at a join -- rather than by
// an operation? ssu.cc points such a Var's def at the join's PNode.
static bool ssu_merge_var(Var *v) {
  PNode *d = v ? v->def : nullptr;
  if (!d) return false;
  for (Vec<PNode *> *ps : {&d->phi, &d->phy})
    for (PNode *p : *ps)
      for (Var *lv : p->lvals)
        if (lv == v) return true;
  return false;
}

void show_numeric_coercions(FA *fa, FILE *fp) {
  coerced_avars.clear();
  foreach_var(collect_coerced);
  if (coerced_avars.n > 1) qsort_by_id(coerced_avars);
  // One line per (location, name). A compiler temporary ("expression") is
  // reported only on a line that names no variable -- the temps on a named
  // variable's line are that variable's own arithmetic, the same fact again.
  //
  // The message is built from the coerced union's own members. It used to
  // say "holds both int and float" whatever they were, so a {bool, int}
  // mix widened to int64 (minpng's `struct.pack('<BHH', bool(last), ...)`)
  // was reported as an int/float one.
  static int dbg_e = -1;
  if (dbg_e < 0) dbg_e = getenv("IFA_DBG_NUMWARN") ? 1 : 0;
  // Origins: a coerced AVar into which an unwidened NARROWER value flows --
  // where the int enters the float. The wide side may itself be widened
  // already (a loop-carried `u = 0` ... `u = halfway`). Every other coerced
  // AVar is attributed to the origins it reads, through coerced AVars and
  // through values that hold only the widened type: once a field is widened a
  // read of it is a plain float64, not annotated itself, while the AVar it
  // feeds was annotated when it was still mixed. One that reaches no origin is
  // reported on its own, as before.
  auto narrow_into = [](AVar *y, AVar *x) {
    Vec<cchar *> k;
    unwidened_kinds(x, k);
    cchar *to_src = numeric_source_name(y->num_coerce);
    for (cchar *nm : k)
      if (nm && nm != to_src) return true;  // string literals: pointer compare is exact
    return false;
  };
  Vec<AVar *> origins;
  for (AVar *y : coerced_avars) {
    bool narrow = false;
    for (AVar *x : y->backward) narrow |= x && narrow_into(y, x);
    if (narrow) origins.set_add(y);
  }
  Map<AVar *, Vec<AVar *> *> reaches;  // origin -> the coerced AVars it widens
  for (AVar *y : coerced_avars) {
    if (origins.set_in(y)) continue;
    Vec<AVar *> seen, work, found;
    seen.set_add(y);
    work.add(y);
    for (int i = 0; i < work.n && i < 5000; i++) {  // bounded; a miss only reports `y` on its own
      Vec<AVar *> rd;
      coerce_reads(work[i], rd);
      for (AVar *x : rd) {
        if (!x || !seen.set_add(x)) continue;
        if (!x->num_coerce) {
          bool widened_only = x->out && x->out->n;
          if (widened_only)
            for (CreationSet *c : x->out->sorted)
              widened_only &= c && c->sym && to_basic_type(c->sym->type) == y->num_coerce;
          if (!widened_only) continue;
        }
        if (origins.set_in(x)) found.set_add(x);
        else work.add(x);
      }
    }
    if (!found.set_count()) {
      origins.set_add(y);
      continue;
    }
    for (AVar *o : found) {
      if (!o) continue;
      Vec<AVar *> *r = reaches.get(o);
      if (!r) reaches.put(o, (r = new Vec<AVar *>));
      r->set_add(y);
    }
  }
  struct Entry {
    char *loc;
    cchar *file;
    int line;
    cchar *name;
    char *what;
    char *nar;  // the narrower kinds, "int" or "bool or int"
    AVar *av;
    cchar *elem_of;  // an unnamed CreationSet member: its container's type, "list"
  };
  // The line of the write that carries `x` into `y`: where `x` is defined,
  // or for a value with no defining node (a constant, a field write's value)
  // the node that owns `x` as a temporary, a node that reads `x` and assigns
  // `y`, or one that reads `x` and a receiver holding `y`'s CreationSet.
  Map<Var *, Vec<std::pair<PNode *, EntrySet *>> *> readers;
  bool readers_built = false;
  auto source_line = [&](AVar *y, AVar *x, cchar **f, int *ln) -> bool {
    if (!readers_built) {
      readers_built = true;
      for (EntrySet *es : fa->ess)
        if (es && es->fun)
          for (PNode *pn : es->fun->fa_all_PNodes)
            for (Vec<Var *> *vs : {&pn->rvals, &pn->tvals})
              for (Var *rv : *vs) {
                if (!rv) continue;
                auto *r = readers.get(rv);
                if (!r) readers.put(rv, (r = new Vec<std::pair<PNode *, EntrySet *>>));
                r->add({pn, es});
              }
    }
    int col = 0;
    // A source with its own defining node (an assignment) is located there,
    // not at whatever copy carries it into `y`.
    if (x->var && x->var->def && extract_pnode_loc(x->var->def, f, ln, &col) && *f && *ln > 0) return true;
    if (x->var)
      if (auto *r = readers.get(x->var))
        for (auto &pe : *r) {
          PNode *pn = pe.first;
          // A temporary the node owns (a setter's value, fill_tvals) is
          // that node's own: the node is the write.
          bool writes = false;
          for (Var *tv : pn->tvals) writes |= tv == x->var;
          if (writes)
            ;
          else if (y->contour_is_entry_set || y->contour == GLOBAL_CONTOUR)
            for (Var *lv : pn->lvals) writes |= lv == y->var;
          else
            for (Var *rv : pn->rvals) {
              AVar *ra = rv && rv != x->var ? rv->avars.get(pe.second) : nullptr;
              if (!ra && rv && rv != x->var) ra = rv->avars.get(GLOBAL_CONTOUR);
              writes |= ra && ra->out && ra->out->in((CreationSet *)y->contour);
            }
          if (writes && extract_pnode_loc(pn, f, ln, &col) && *f && *ln > 0) return true;
        }
    return find_avar_user_loc(x, f, ln, &col) && *f && *ln > 0;
  };
  // A variable SSU does not rename (a module global) has one Var for every
  // write, and Var::def names whichever write SSU visited last, so it moves
  // whenever the control flow does (issues/175's operator checks moved
  // `x = True; if c > 5: x = 7` from line 9 to 11). Report its first write.
  Map<Var *, Vec<PNode *> *> writes;
  bool writes_built = false;
  auto first_write = [&](Var *v, cchar **f, int *ln) -> bool {
    if (!writes_built) {
      writes_built = true;
      for (EntrySet *es : fa->ess)
        if (es && es->fun)
          for (PNode *pn : es->fun->fa_all_PNodes)
            for (Var *lv : pn->lvals) {
              if (!lv) continue;
              auto *w = writes.get(lv);
              if (!w) writes.put(lv, (w = new Vec<PNode *>));
              w->set_add(pn);
            }
    }
    auto *w = writes.get(v);
    if (!w || w->set_count() < 2) return false;
    bool found = false;
    for (PNode *pn : *w) {
      cchar *pf = nullptr;
      int pl = 0, pc = 0;
      if (!pn || !extract_pnode_loc(pn, &pf, &pl, &pc) || !pf || pl <= 0) continue;
      if (!found || (!strcmp(pf, *f) && pl < *ln)) *f = pf, *ln = pl, found = true;
    }
    return found;
  };
  auto entry_for = [&](AVar *av) -> Entry * {
    cchar *filename = nullptr;
    int line = 0, col = 0;
    bool found = (av->var && first_write(av->var, &filename, &line)) || find_avar_user_loc(av, &filename, &line, &col);
    // A field or element has no line of its own (find_avar_user_loc gives its
    // class's): report it at its first write.
    if (!av->contour_is_entry_set && av->contour != GLOBAL_CONTOUR) found = false, filename = nullptr, line = 0;
    if ((!found || !filename || line <= 0) && origins.set_in(av))
      for (AVar *x : av->backward) {
        Vec<cchar *> k;
        unwidened_kinds(x, k);
        cchar *f = nullptr;
        int ln = 0;
        if (k.set_count() && source_line(av, x, &f, &ln) && (!filename || (!strcmp(f, filename) && ln < line))) {
          filename = f;
          line = ln;
          found = true;
        }
      }
    if (!found || !filename || line <= 0) return nullptr;
    char loc[512];
    snprintf(loc, sizeof(loc), "%s:%d", filename, line);
    // Members in a fixed order (bool, int, float, complex), not hash order.
    static const int order[] = {-1, IF1_NUM_KIND_UINT, IF1_NUM_KIND_INT, IF1_NUM_KIND_FLOAT, IF1_NUM_KIND_COMPLEX};
    cchar *to = av->num_coerce->name ? av->num_coerce->name : "?";
    cchar *to_src = numeric_source_name(av->num_coerce);
    Vec<cchar *> ordered, narrow;
    Vec<Sym *> *held_basics = coerce_members.get(av);
    if (!held_basics) return nullptr;
    for (int k : order)
      for (Sym *bt : *held_basics) {
        if (!bt || !bt->num_kind || (k < 0) != (bt == sym_bool) || (k >= 0 && bt->num_kind != k)) continue;
        cchar *nm = numeric_source_name(bt);
        bool seen = false;
        for (cchar *o : ordered) seen |= !strcmp(o, nm);
        if (!seen) ordered.add(nm);
      }
    for (cchar *nm : ordered)
      if (strcmp(nm, to_src)) narrow.add(nm);
    char held[256], nar[256], what[1024];
    join_names(ordered, " and ", held, sizeof(held));
    join_names(narrow, " or ", nar, sizeof(nar));
    if (ordered.n == 2) snprintf(held, sizeof(held), "both %s and %s", ordered[0], ordered[1]);
    if (narrow.n)
      snprintf(what, sizeof(what), "holds %s; widened to %s, so %s %s value in it prints as %s %s (CPython keeps the %s)",
               held, to, a_or_an(narrow[0]), nar, a_or_an(to_src), to_src, nar);
    else  // only widths of one source type, e.g. int32 and int64: nothing prints differently
      snprintf(what, sizeof(what), "holds %s values of different widths; widened to %s", held, to);
    return new Entry{dupstr(loc), filename, line, av->var && av->var->sym ? av->var->sym->name : nullptr, dupstr(what),
                     dupstr(nar), av,
                     !av->contour_is_entry_set && av->contour != GLOBAL_CONTOUR && !(av->var && av->var->sym && av->var->sym->name)
                         ? ((CreationSet *)av->contour)->sym->name
                         : nullptr};
  };
  auto by_loc = [](const void *a, const void *b) {
    Entry *x = *(Entry *const *)a, *y = *(Entry *const *)b;
    // By file, then by NUMERIC line: "f.py:10" sorts before "f.py:3".
    if (int c = strcmp(x->file, y->file)) return c;
    if (int c = (x->line > y->line) - (x->line < y->line)) return c;
    if (!x->name || !y->name) {
      if (int c = (x->name ? 0 : 1) - (y->name ? 0 : 1)) return c;
    } else if (int c = strcmp(x->name, y->name))
      return c;
    return strcmp(x->what, y->what);
  };
  // The reported lines of a set of entries, deduplicated as the warnings are.
  auto kept = [](Vec<Entry *> &es, Vec<Entry *> &out) {
    for (int i = 0; i < es.n; i++) {
      Entry *e = es[i];
      if (i && !strcmp(es[i - 1]->loc, e->loc)) {
        if (!e->name) continue;  // this line already named a variable
        if (es[i - 1]->name && !strcmp(es[i - 1]->name, e->name)) continue;
      }
      out.add(e);
    }
  };
  Vec<Entry *> es;
  for (AVar *o : origins) {
    Entry *e = o ? entry_for(o) : nullptr;
    if (e) es.add(e);
    if (dbg_e && o) {
      Vec<AVar *> *r = reaches.get(o);
      fprintf(stderr, "[numwarn] origin av%d '%s' %s%d at %s reaches %d\n", o->id,
              o->var && o->var->sym && o->var->sym->name ? o->var->sym->name : "-",
              o->contour_is_entry_set ? "es" : o->contour == GLOBAL_CONTOUR ? "global" : "cs",
              o->contour_is_entry_set ? ((EntrySet *)o->contour)->id
              : o->contour == GLOBAL_CONTOUR ? 0 : ((CreationSet *)o->contour)->id,
              e ? e->loc : "(no line)", r ? r->set_count() : 0);
    }
  }
  qsort(es.v, es.n, sizeof(es[0]), by_loc);
  Vec<Entry *> shown;
  kept(es, shown);
  for (int i = 0; i < shown.n; i++) {
    Entry *e = shown[i];
    // Every origin reported on this line, with its sources and its reach.
    Vec<AVar *> here, reach;
    for (Entry *x : es)
      if (!strcmp(x->loc, e->loc) && (!e->name || (x->name && !strcmp(x->name, e->name)))) here.set_add(x->av);
    Vec<int> narrow_lines, wide_lines;
    cchar *to_src = numeric_source_name(e->av->num_coerce);
    for (AVar *o : here) {
      if (!o) continue;
      for (AVar *x : o->backward) {
        if (!x) continue;
        // A source already widened (the loop-carried side of `u = 0` ...
        // `u = halfway`) is the wide side.
        Vec<cchar *> k;
        unwidened_kinds(x, k);
        if (!k.set_count() && x->num_coerce) k.set_add(to_src);
        if (!k.set_count()) continue;
        cchar *f = nullptr;
        int ln = 0;
        if (!source_line(o, x, &f, &ln) || strcmp(f, e->file)) continue;
        (narrow_into(o, x) ? narrow_lines : wide_lines).add(ln);
      }
      if (Vec<AVar *> *r = reaches.get(o))
        for (AVar *y : *r) if (y) reach.set_add(y);
    }
    char from[512] = "";
    auto lines_of = [](Vec<int> &v, char *buf, int size) {
      Vec<int> s;
      for (int x : v) if (x) s.add(x);
      std::sort(s.v, s.v + s.n);
      s.n = std::unique(s.v, s.v + s.n) - s.v;
      buf[0] = 0;
      int shown = std::min(s.n, 4);
      for (int j = 0; j < shown; j++) {
        int n = strlen(buf);
        snprintf(buf + n, size - n, "%s%d", j == 0 ? "" : j == s.n - 1 ? " and " : ", ", s[j]);
      }
      if (s.n > shown) {
        int n = strlen(buf);
        snprintf(buf + n, size - n, " and %d more", s.n - shown);
      }
      return s.n;
    };
    char nl[128], wl[128];
    int nn = lines_of(narrow_lines, nl, sizeof(nl)), nw = lines_of(wide_lines, wl, sizeof(wl));
    // Sources all on the warning's own line (a merge inside a library call,
    // `sum`'s start) say nothing the location does not.
    bool elsewhere = false;
    for (int x : narrow_lines) elsewhere |= x != e->line;
    for (int x : wide_lines) elsewhere |= x != e->line;
    if (!elsewhere)
      ;
    else if (nn && nw && e->nar[0])
      snprintf(from, sizeof(from), ". The %s comes from line%s %s, the %s from line%s %s", e->nar, nn > 1 ? "s" : "", nl,
               to_src, nw > 1 ? "s" : "", wl);
    else if (nn && e->nar[0])
      snprintf(from, sizeof(from), ". The %s comes from line%s %s", e->nar, nn > 1 ? "s" : "", nl);
    // The expressions this origin widens, as they would have been reported.
    Vec<Entry *> rs, rshown;
    for (AVar *y : reach)
      // A value an SSU merge defines (a phi or phy at a join) is a variable
      // carried across control flow, not another expression the origin
      // widens; it counted once per join, so issues/175's operator checks,
      // which add joins, changed the count.
      if (y && y->var && ssu_merge_var(y->var))
        continue;
      else if (Entry *x = y ? entry_for(y) : nullptr)
        if (strcmp(x->loc, e->loc)) rs.add(x);
    qsort(rs.v, rs.n, sizeof(rs[0]), by_loc);
    kept(rs, rshown);
    char also[256] = "";
    if (rshown.n) {
      int lo = rshown[0]->line, hi = rshown[0]->line;
      bool one_file = true;
      for (Entry *x : rshown) {
        lo = std::min(lo, x->line);
        hi = std::max(hi, x->line);
        one_file &= !strcmp(x->file, e->file);
      }
      if (one_file && lo == hi)
        snprintf(also, sizeof(also), "%s widens 1 more expression, on line %d", from[0] ? "; it" : ". It", lo);
      else if (one_file)
        snprintf(also, sizeof(also), "%s widens %d more expressions, on lines %d-%d", from[0] ? "; it" : ". It",
                 rshown.n, lo, hi);
      else
        snprintf(also, sizeof(also), "%s widens %d more expression%s", from[0] ? "; it" : ". It", rshown.n,
                 rshown.n > 1 ? "s" : "");
    }
    if (dbg_e)
      for (Entry *x : rshown) fprintf(stderr, "[numwarn] %s <- %s\n", x->loc, e->loc);
    if (e->name)
      fprintf(fp, "%s: warning: '%s' %s%s%s. Permissive numeric coercion, refused under --strict (issues/171)\n",
              e->loc, e->name, e->what, from, also);
    else if (e->elem_of)
      fprintf(fp, "%s: warning: the elements of this %s hold%s%s%s. Permissive numeric coercion, refused under --strict (issues/171)\n",
              e->loc, e->elem_of, e->what + (strncmp(e->what, "holds", 5) ? 0 : 5), from, also);
    else
      fprintf(fp, "%s: warning: an expression %s%s%s. Permissive numeric coercion, refused under --strict (issues/171)\n",
              e->loc, e->what, from, also);
  }
  coerced_avars.clear();
}

// ifa/issues/112: this used to walk `v->avars` by raw slot index. That
// map is keyed by EntrySet POINTERS, so the walk followed heap layout --
// and because the body `return`s after the FIRST AVar carrying an
// unused closure, WHICH AVar got cleaned moved between runs of the same
// compile. Measured on msp_ss: one AVar came out `{closure}` in some
// runs and `{void_type}` in others, and that fed its Var's type, the
// inlining decisions that compare types by pointer, and finally the
// emitted C.
//
// Fixed by walking in AVar-id order. NOTE the `return` is still
// suspicious on its own terms -- it means only ONE AVar per Var is ever
// cleaned, where `break` (clean every AVar) looks like the intent. That
// is a behaviour question, deliberately not changed here; this commit
// only makes the existing choice reproducible.
static void remove_unused_closures(Var *v) {
  Vec<AVar *> avs;
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key && v->avars[i].value) avs.add(v->avars[i].value);
  if (avs.n > 1) qsort_by_id(avs);
  for (AVar *av : avs)
    {
      for (CreationSet *cs : av->out->sorted) if (cs->sym == sym_closure && !cs->closure_used) {
        Vec<CreationSet *> css;
        for (CreationSet *cs : av->out->sorted) {
          if (cs->sym == sym_closure && !cs->closure_used) {
            if (!av->unused_closures) av->unused_closures = new Vec<CreationSet *>;
            av->unused_closures->add(cs);  // `sorted`: one each, in order
            continue;
          }
          css.add(cs);
        }
        av->out = make_AType(css);
        break;
      }
    }
}

// pyc issues/255: a closure nothing calls still says "not None" where the two
// meet: dropping it there made `cb is None` true of `cb = o.g if c else None`.
static void keep_closures_beside_nil(Var *v) {
  form_AVarMapElem(x, v->avars) {
    if (!x->value || !x->value->out->in(fa->type_world.nil_type->sorted[0])) continue;
    for (CreationSet *cs : x->value->out->sorted) if (cs->sym == sym_closure) cs->closure_used = 1;
  }
}

static void remove_unused_closures() {
  foreach_var(keep_closures_beside_nil);
  foreach_var(remove_unused_closures);
}

// ifa/issues/098's invariant check, gated on IFA_DBG_EDGEARGS (same
// zero-cost-when-off shape as the PYC_DBG_* probes elsewhere in this
// file). If a call is reachable then some execution schedule reaches
// it, and in that schedule every actual argument holds a value -- so a
// call edge whose arguments this pass RECORDED must, at quiescence,
// have a non-bottom `out` at every one of them. Non-empty `e->args` is
// exactly the "recorded this pass" test: clear_results empties it
// before every pass and only record_args_rets (reached through a
// successful dispatch) refills it. A survivor is therefore an edge
// holding some OTHER pass's actuals, which is precisely the failure 098
// documents -- its worst-pass reading on the old reset scheme was 1207
// (chess), 599 (rdb), 382 (sudoku5), 252 (msp_ss), 235 (mastermind2);
// it is 0 on every pass of every shedskin example now. Kept because the fix (see clear_results /
// analyze_to_convergence) is easy to silently undo: anything that
// re-narrows the reset's domain, or re-introduces a pass that skips it,
// shows up here immediately.
//   IFA_DBG_EDGEARGS=1 ./pyc prog.py 2>&1 | grep EDGEARG
static void audit_edge_arg_values() {
  if (!getenv("IFA_DBG_EDGEARGS")) return;
  int bad = 0;
  for (AEdge *e : fa->all_aedges) {
    if (!e->to || !e->from || !e->match) continue;
    Vec<MPosition *> positions;
    positional_arg_positions_in_order(e, positions);
    for (MPosition *p : positions) {
      AVar *actual = e->args.get(p);
      if (!actual || actual->out != fa->type_world.bottom_type) continue;
      bad++;
      fprintf(stderr, "EDGEARG pass=%d e=%d %s -> %s pos=%d actual=av%d\n", analysis_pass, e->id,
              e->from->fun && e->from->fun->sym && e->from->fun->sym->name ? e->from->fun->sym->name : "?",
              e->to->fun && e->to->fun->sym && e->to->fun->sym->name ? e->to->fun->sym->name : "?",
              (int)Position2int(p->last()), actual->id);
    }
  }
  fprintf(stderr, "EDGEARG SUMMARY pass=%d stale_bottom_args=%d edges=%d\n", analysis_pass, bad,
          fa->all_aedges.n);
}

// ifa/issues/074: freeze each reached contour's converged formal types
// into its durable type key, for the NEXT pass's compatibility matching.
// Taken here, after the flow fixpoint, so the value is whole-pass
// invariant rather than a mid-pass snapshot.
// ifa/issues/074: is a contour's NAME stable from pass to pass?
//
// A splitter that keeps firing on the same contour is doing one of two
// very different things. If the contour's converged formal types GREW,
// the analysis is discovering polymorphism and will stop once the type
// lattice tops out -- slow, but terminating. If they CHANGED
// non-monotonically -- the contour lost a CreationSet it held last pass
// -- the naming itself is oscillating, and no amount of extra passes
// converges it. IFA_DBG_KEYDRIFT=1 separates the two.
Vec<Fun *> kd_flip_funs;


static void capture_type_keys() {
  bool drift = getenv("IFA_DBG_KEYDRIFT") != nullptr;
  if (!drift && selfprod_enabled() < 3) return;
  for (EntrySet *es : fa->entry_set_done) if (es && es->fun) {
    int grew = 0, shrank = 0, fresh = es->type_key_pass < 0;
    unsigned int h = 0;
    int i = 0;
    form_MPositionAVar(x, es->args) {
      if (!x->key->is_positional() || !x->value) continue;
      AType *now = x->value->out->type;
      h += (unsigned int)(uintptr_t)now * open_hash_primes[i++ % 256];
      if (drift) {
        if (!fresh) {
          AType *was = es->type_key.get(x->key);
          if (was && was != now) {
            // lost something it held last pass == non-monotone rename
            if (type_diff(was, now) != fa->type_world.bottom_type) shrank = 1;
            else grew = 1;
          }
        }
      }
      es->type_key.put(x->key, now);
    }
    es->type_key_pass = analysis_pass;
    // key(N) == key(N-2) != key(N-1): a period-2 flip-flop, which no
    // number of further passes resolves. Distinct from a key that is
    // still moving monotonically toward a fixed point. key_hash[0] is
    // this pass's, [1] the previous pass's -- PYC_SELFPROD=5 reads them
    // as a per-contour "has stopped moving" test, so they are maintained
    // whenever the key is captured at all, not only under the probe.
    int flip = !fresh && h != es->key_hash[0] && h == es->key_hash[1];
    es->key_hash[2] = es->key_hash[1];
    es->key_hash[1] = es->key_hash[0];
    es->key_hash[0] = h;
    if (!drift) continue;
    if (fresh) ++census.kd_new;
    else if (flip) {
      ++census.kd_flip;
      kd_flip_funs.set_add(es->fun);
    } else if (shrank)
      ++census.kd_shrank;
    else if (grew)
      ++census.kd_grew;
    else
      ++census.kd_stable;
  }
}




void keyspace_cpa(AEdge *e, Vec<MPosition *> &pos, int i, std::string &tup, std::set<std::string> &out,
                         int &budget) {
  if (budget <= 0) return;
  if (i == pos.n) {
    out.insert(tup);
    --budget;
    return;
  }
  AVar *a = e->args.get(pos[i]);
  if (!a) return keyspace_cpa(e, pos, i + 1, tup, out, budget);
  AType *t = type_intersection(a->out->type, e->match->formal_filters.get(pos[i]));
  size_t keep = tup.size();
  for (CreationSet *cs : t->sorted) {
    tup += std::to_string(cs ? cs->id : -1) + ",";
    keyspace_cpa(e, pos, i + 1, tup, out, budget);
    tup.resize(keep);
  }
}

void element_census(ElemCensus &c) {
  for (CreationSet *cs : fa->css) if (cs && cs->sym && cs->sym->element) {
    ++c.n_cs;
    if (cs->defs.set_count() > 1) ++c.n_multidef;
    c.cs_count[cs->sym]++;
    // READ-ONLY, and it must stay that way. get_element_avar() is not an
    // accessor: it calls unique_AVar (which CREATES the AVar when absent)
    // and sets cs->added_element_var, and that flag gates element numeric
    // coercion in fa_coerce_numeric_confluences. A probe that called it
    // would be mutating the analysis it is measuring. A CS with no element
    // AVar is counted with a bottom element channel -- its content, if
    // any, is in `vars` and is read below -- and tallied as `novar`.
    AType *et = nullptr;
    if (cs->added_element_var) {
      if (AVar *e = unique_AVar(cs->sym->element->var, cs)) et = e->out ? e->out->type : nullptr;
    } else {
      ++c.n_novar;
    }
    c.types[cs->sym].insert((void *)et);
    std::set<int> merged;
    std::string pkey = "e:";
    bool has_scalar = false, has_container = false;
    auto absorb = [&](AType *t, std::string &into) {
      if (!t) return;
      for (CreationSet *x : t->sorted) {
        int id = x->sym ? x->sym->id : -1;
        merged.insert(id);
        into += " " + std::to_string(id);
        if (x->sym && x->sym->element)
          has_container = true;
        else if (x->sym && x->sym->type && x->sym->type->num_kind)
          has_scalar = true;
      }
    };
    absorb(et, pkey);
    for (AVar *iv : cs->vars) {
      pkey += "|";
      absorb(iv && iv->out ? iv->out->type : nullptr, pkey);
    }
    std::string mkey;
    for (int id : merged) mkey += " " + std::to_string(id);
    c.shapes[cs->sym].insert(mkey);
    c.pshapes[cs->sym].insert(pkey);
    if (merged.empty()) ++c.n_empty;
    if (has_scalar && has_container) ++c.n_mixed;
  }
}



// ifa/178: IFA_DBG_GATE=<fun>|* -- per contour of <fun>, every call whose
// result is bottom at the end of the pass, and whether it gates the walk
// (gate_send).
static void report_gated_calls() {
  cchar *want = getenv("IFA_DBG_GATE");
  if (!want) return;
  for (EntrySet *es : fa->ess) if (es && es->fun && es->fun->sym && es->fun->sym->name) {
    const bool all = !strcmp(want, "*");
    if (!all && strcmp(es->fun->sym->name, want)) continue;
    for (PNode *p : es->fun->fa_send_PNodes) {
      if (p->prim || p->lvals.n != 1 || !es->live_pnodes.set_in(p)) continue;
      AVar *r = make_AVar(p->lvals[0], es);
      if (r->out != fa->type_world.bottom_type) continue;
      fprintf(stderr, "[gate] p=%d es=%d %s line=%d gated=%d callee:", analysis_pass, es->id, es->fun->sym->name,
              p->code ? p->code->line() : -1, r->gates_flow ? 1 : 0);
      AVar *f = make_AVar(p->rvals[0], es);
      for (CreationSet *c : f->out->sorted) if (c && c->sym)
        fprintf(stderr, " %s", c->sym->name ? c->sym->name : "?");
      fprintf(stderr, " | args:");
      for (int i = 1; i < p->rvals.n; i++) {
        AVar *a = make_AVar(p->rvals[i], es);
        fprintf(stderr, " [");
        for (CreationSet *c : a->out->sorted) if (c && c->sym)
          fprintf(stderr, "%s%s ", c->sym->name ? c->sym->name : "?", c->sym->is_constant ? "(k)" : "");
        fprintf(stderr, "]");
      }
      fprintf(stderr, "\n");
    }
    if (all) continue;
    for (int ri = 0; ri < es->rets.n; ri++) if (AVar *r = es->rets.v[ri]) {
      fprintf(stderr, "[gate-ret] p=%d es=%d ret%d:", analysis_pass, es->id, ri);
      for (CreationSet *c : r->out->sorted) if (c && c->sym)
        fprintf(stderr, " %s#%d%s", c->sym->name ? c->sym->name : "?", c->id, c->sym->is_constant ? "(k)" : "");
      fprintf(stderr, "\n");
    }
    for (MPosition *pp : es->fun->positional_arg_positions) {
      AVar *f = es->args.get(pp);
      if (!f) continue;
      fprintf(stderr, "[gate-formal] p=%d es=%d %s in{", analysis_pass, es->id,
              (f->var && f->var->sym && f->var->sym->name) ? f->var->sym->name : "?");
      for (CreationSet *c : f->in->sorted) if (c && c->sym)
        fprintf(stderr, "%s%s ", c->sym->name ? c->sym->name : "?", c->sym->is_constant ? "(k)" : "");
      fprintf(stderr, "} :");
      for (AVar *b : f->backward) if (b) {
        fprintf(stderr, " <-av%d{", b->id);
        for (CreationSet *c : b->out->sorted) if (c && c->sym)
          fprintf(stderr, "%s%s ", c->sym->name ? c->sym->name : "?", c->sym->is_constant ? "(k)" : "");
        fprintf(stderr, "}");
      }
      fprintf(stderr, "\n");
    }
    for (PNode *p : es->fun->fa_if_PNodes) {
      AVar *c = make_AVar(p->rvals[0], es);
      fprintf(stderr, "[gate-if] p=%d es=%d line=%d live=%d succ_live=%d/%d cond:", analysis_pass, es->id,
              p->code ? p->code->line() : -1, es->live_pnodes.set_in(p) ? 1 : 0,
              p->cfg_succ.n > 0 && es->live_pnodes.set_in(p->cfg_succ[0]) ? 1 : 0,
              p->cfg_succ.n > 1 && es->live_pnodes.set_in(p->cfg_succ[1]) ? 1 : 0);
      for (CreationSet *cs : c->out->sorted) if (cs && cs->sym)
        fprintf(stderr, " %s%s", cs->sym->name ? cs->sym->name : "?", cs->sym->is_constant ? "(k)" : "");
      fprintf(stderr, "\n");
    }
  }
}

static bool settle_gated_contours();

// ifa/178: liveness at quiescence. A gate (gate_send) is decided during
// the walk, and liveness only grows within a pass, so code walked BEFORE
// its gate engaged stays live: `r = evaluate(e.rhs)` was walked while
// `e.rhs` was still bottom (no edge, so no gate), and its move kept the
// call's bottom result `live_arg` after `e.rhs` became `{None}` and the
// call gated. Re-derive each contour's live set on the converged state:
// what the walk reached, cut at every send still gated.
//
// The gate itself is asked again here too. During the walk a call's gate
// can almost never engage: gate_send needs the call's edge in out_edges
// and the callee's live set, and the walk has only just ENQUEUED the edge
// (analyze_edge adds it later) -- so `r = get(None)` walked straight on.
// It worked only when a pass started from the previous pass's edges,
// which the post-inlining re-analysis did by skipping its reset. On the
// converged graph the question has its real answer. Iterated, because
// cutting a contour's exit out of its live set gates its own callers.
//
// ifa/049 asks its two questions here for the same reason: whether a
// contour RETURNS (`returns`), and so whether a call's exception check may
// take its normal branch. During the walk the check is usually reached
// before the call's edge exists, so it walked both branches.
static void settle_gated_liveness() {
  for (bool changed = true; changed;) {
    changed = settle_gated_contours();
    for (EntrySet *es : fa->ess) if (es && es->fun && es->fun->entry)
      for (PNode *p : es->fun->fa_send_PNodes)
        if (p->lvals.n == 1 && es->live_pnodes.set_in(p) && !make_AVar(p->lvals[0], es)->gates_flow &&
            gate_send(p, es))
          changed = true;
  }
  // ifa/049: a contour reached only from a send that is no longer live --
  // `a, b = header()` destructuring the result of a call that can only
  // raise, walked before the call's edge existed -- is not reached at all,
  // and its bottom-typed arguments are not violations. Keep the contours
  // reachable from the top through live sends.
  if (!fa->top_edge || !fa->top_edge->to) return;
  Vec<EntrySet *> reached, stack, roots;
  root_entry_sets(roots);
  for (EntrySet *r : roots)
    if (reached.set_add(r)) stack.add(r);
  // Through out_edge_map, keyed by the SENDING node, exactly as clone.cc
  // builds Fun::calls: an AEdge's own `pnode` is not always that node (a
  // method call through a bound closure, pygmy's `self.isoccluded(...)`),
  // and asking it dropped contours that live calls still reach.
  while (stack.n) {
    EntrySet *es = stack.pop();
    for (int i = 0; i < es->out_edge_map.n; i++) {
      PNode *pn = es->out_edge_map[i].key;
      Vec<AEdge *> *m = es->out_edge_map[i].value;
      if (!pn || !m || !es->live_pnodes.set_in(pn)) continue;
      for (AEdge *e : *m)
        if (e && e->to && es->out_edges.set_in(e) && reached.set_add(e->to)) stack.add(e->to);
    }
  }
  Vec<EntrySet *> done;
  for (EntrySet *es : fa->entry_set_done) if (es && reached.set_in(es)) done.set_add(es);
  fa->entry_set_done.move(done);
}

// Re-derive every contour's live set and `returns`. Returns true if
// anything changed. A contour is reached from its entry through the nodes
// the walk made live, except:
//  - not past a send still gated (ifa/178);
//  - at an exception check whose call never returns, only into the
//    pending-exception branch (ifa/049);
//  - from an `exc_exit` goto, its path to the exit is live but does not
//    make the contour RETURN, and an exit reached only that way does not
//    read the return value (ifa/049).
static bool settle_gated_contours() {
  bool changed = false;
  for (EntrySet *es : fa->ess) if (es && es->fun && es->fun->entry) {
    Vec<PNode *> keep, stack, exc_only;
    bool normal_exit = false, raises = false;
    if (es->live_pnodes.set_in(es->fun->entry)) { keep.set_add(es->fun->entry); stack.add(es->fun->entry); }
    while (stack.n) {
      PNode *p = stack.pop();
      if (p == es->fun->exit) normal_exit = true;
      if (p->code->kind == Code_SEND && p->lvals.n == 1 && make_AVar(p->lvals[0], es)->gates_flow) {
        if (make_AVar(p->lvals[0], es)->gate_raises) raises = true;
        continue;
      }
      if (p->code->kind == Code_GOTO && p->code->exc_exit) {
        raises = true;
        for (PNode *n = p->cfg_succ.n == 1 ? p->cfg_succ[0] : nullptr; n;
             n = n->cfg_succ.n == 1 ? n->cfg_succ[0] : nullptr) {
          if (!es->live_pnodes.set_in(n)) break;
          if (!keep.set_in(n)) exc_only.set_add(n);
          if (n == es->fun->exit) break;
        }
        continue;
      }
      if (p->code->kind == Code_IF && p->cfg_succ.n == 2) {
        PNode *call = exc_check_call(p);
        if (call && call_never_returns(call, es)) {
          PNode *n = p->cfg_succ[1];
          if (es->live_pnodes.set_in(n) && keep.set_add(n)) stack.add(n);
          continue;
        }
      }
      for (PNode *n : p->cfg_succ)
        if (es->live_pnodes.set_in(n) && keep.set_add(n)) stack.add(n);
    }
    // An exceptional-path node the normal walk also reached is just live.
    Vec<PNode *> exc_path;
    for (PNode *n : exc_only) if (n && !keep.set_in(n)) exc_path.set_add(n);
    bool returns = !es->fun->exit || normal_exit;
    bool same = es->returns == returns && es->raises == raises && keep.set_count() + exc_path.set_count() == es->live_pnodes.set_count();
    if (same)
      for (PNode *p : es->live_pnodes) if (p && !keep.set_in(p) && !exc_path.set_in(p)) { same = false; break; }
    if (same) continue;
    changed = true;
    es->returns = returns;
    es->raises = raises;
    // Over every node, not just the ones dropped here: selective
    // invalidation (ifa/111 M3) preserves an AVar, live_arg included, across
    // passes, so a read walked in an EARLIER pass can still be marked.
    for (PNode *p : es->fun->fa_all_PNodes) if (p && !keep.set_in(p))
      for (Var *v : p->rvals) make_AVar(v, es)->live_arg = 0;
    es->live_pnodes.clear();
    for (PNode *p : keep) if (p) {
      es->live_pnodes.set_add(p);
      for (Var *v : p->rvals) make_AVar(v, es)->live_arg = 1;
    }
    for (PNode *p : exc_path) if (p) es->live_pnodes.set_add(p);
  }
  return changed;
}

// issues/196 probe (PYC_DBG_CSWIDTH=ID[,ID...]): at the end of every flow,
// each named CreationSet's element width (CreationSets in its element
// type), its creation-point count, and how many of those creation points
// are in each function, top five.
static void report_cs_width() {
  cchar *e = getenv("PYC_DBG_CSWIDTH");
  if (!e) return;
  for (cchar *p = e; p && *p; p = strchr(p, ',') ? strchr(p, ',') + 1 : nullptr) {
    int id = atoi(p);
    for (CreationSet *cs : fa->css) {
      if (!cs || cs->id != id) continue;
      AVar *el = cs->added_element_var ? get_element_avar(cs) : nullptr;
      int w = el && el->out ? el->out->sorted.n : -1;
      std::map<std::string, int> per;
      for (AVar *d : cs->defs) {
        if (!d || !d->contour_is_entry_set || !d->contour) continue;
        EntrySet *es = (EntrySet *)d->contour;
        Sym *fs = es->fun ? es->fun->sym : nullptr;
        std::string k = fs && fs->name ? fs->name : "?";
        if (fs && fs->ast) k += std::string("@") + fs->ast->pathname() + ":" + std::to_string(fs->ast->line());
        per[k]++;
      }
      std::vector<std::pair<int, std::string>> v;
      for (auto &kv : per) v.push_back({kv.second, kv.first});
      std::sort(v.rbegin(), v.rend());
      fprintf(stderr, "CSWIDTH p=%d cs=%d elem=%d defs=%d funs=%d top:", analysis_pass, id, w, cs->defs.n, (int)v.size());
      for (int i = 0; i < (int)v.size() && i < 5; i++) fprintf(stderr, " %d:%s", v[i].first, v[i].second.c_str());
      fprintf(stderr, "\n");
    }
  }
}

// issues/196 probe, with PYC_DBG_CSWIDTH: how many CreationSets have an
// irrepresentable element (cs_elem_irrepresentable), their creation
// points in total, and the widest element among them.
static void report_cs_irrep_total() {
  if (!getenv("PYC_DBG_CSWIDTH")) return;
  int n = 0, defs = 0, widest = 0, widest_id = -1;
  for (CreationSet *cs : fa->css) {
    if (!cs || !cs->sym || !cs_elem_irrepresentable(cs)) continue;
    n++;
    defs += cs->defs.n;
    AVar *el = cs->added_element_var ? get_element_avar(cs) : nullptr;
    int w = el && el->out ? el->out->sorted.n : 0;
    if (w > widest) { widest = w; widest_id = cs->id; }
  }
  fprintf(stderr, "CSIRREP p=%d css=%d defs=%d widest=%d(cs%d) total_css=%d\n", analysis_pass, n, defs, widest,
          widest_id, fa->css.n);
}

// ifa/111 probe (PYC_DBG_PASSCONT): per pass, the contours reached and
// allocated, and how many reached EntrySets DUPLICATE another of the same
// function by converged formal types (canonical ATypes are hash-consed, so
// pointer equality is type equality). A duplicate is a contour a
// types-only derivation (shedskin's CPA) would fold into its sibling:
// its existence is carried by the split decision, not by the types.
static void report_pass_contours() {
  report_cs_width();
  report_cs_irrep_total();
  static int on = -1;
  if (on < 0) on = getenv("PYC_DBG_PASSCONT") ? 1 : 0;
  if (!on) return;
  std::map<std::pair<Fun *, std::vector<AType *>>, int> groups;
  int funs_split = 0;
  std::map<Fun *, int> per_fun;
  for (EntrySet *es : fa->ess) {
    if (!es || !es->fun) continue;
    std::vector<AType *> key;
    for (MPosition *mp : es->fun->positional_arg_positions) {
      AVar *a = es->args.get(mp);
      key.push_back(a && a->out ? a->out->type : nullptr);
    }
    groups[{es->fun, key}]++;
    per_fun[es->fun]++;
  }
  int dups = 0, dup_groups = 0;
  for (auto &g : groups) if (g.second > 1) { dups += g.second - 1; ++dup_groups; }
  for (auto &f : per_fun) if (f.second > 1) ++funs_split;
  fprintf(stderr, "PASSCONT pass=%d ess=%d css=%d all_ess=%d all_css=%d funs=%zu funs_split=%d type_dup_ess=%d dup_groups=%d\n",
          analysis_pass, fa->ess.n, fa->css.n, fa->all_entry_sets.n, fa->all_creation_sets.n, per_fun.size(), funs_split,
          dups, dup_groups);
}

static void complete_pass() {
  settle_gated_liveness();
  report_gated_calls();
  report_stage_churn();
  report_cs_population();
  report_element_types();
  report_fun_contours();
  report_keyspace();
  capture_type_keys();
  report_degenerate_avars();
  report_keydrift();
  report_incompat();
  report_dead_stores();  // ifa/191
  report_overwrite_probe();  // ifa/191
  report_retconf();  // ifa/157
  audit_edge_arg_values();
  collect_results();
  report_pass_contours();  // ifa/111
  collect_argument_type_violations();
  collect_member_violations();
  if (getenv("IFA_DBG_DISPATCHFAIL"))
    fprintf(stderr, "DISPATCHFAIL pass=%d total=%ld sites=%ld reported=%ld\n", analysis_pass,
            fa->dbg_dispatch_total_sites, fa->dbg_dispatch_fail_sites, fa->dbg_dispatch_fail_reported);
  collect_var_type_violations();
  // ifa/issues/104: of the VIOLATIONS actually recorded, how many are on
  // an AVar whose type holds tuples of DIFFERING ARITY? That is the
  // direct "do mixed-arity tuples cause real failures here" question --
  // as opposed to merely occurring. Probe-only.
  if (getenv("IFA_DBG_ARITYVIOL")) {
    int nviol = 0, narity = 0, ntuple = 0, nhomo_arity = 0;
    for (ATypeViolation *v : fa->type_violations) {
      if (!v || !v->av || !v->av->out || !v->av->out->type) continue;
      ++nviol;
      int ntup = 0, n0 = -1;
      bool mixed = false;
      for (CreationSet *c : v->av->out->type->sorted) {
        if (!c->sym || c->sym != sym_tuple) continue;
        ++ntup;
        if (n0 < 0) n0 = c->vars.n;
        else if (n0 != c->vars.n) mixed = true;
      }
      if (ntup > 1) ++ntuple;
      if (mixed) {
        ++narity;
        // Would one variable-length homogeneous tuple<T> cover this? Only
        // if every tuple in the union is monomorphic AND they agree.
        Sym *e0 = nullptr;
        bool homo = true;
        for (CreationSet *c : v->av->out->type->sorted) {
          if (!c->sym || c->sym != sym_tuple) continue;
          for (AVar *fv : c->vars) if (fv) {
            Sym *t = fv->out ? basic_type(fa, fv->out, (Sym *)-1) : nullptr;
            if (!t) { homo = false; break; }
            if (!e0) e0 = t;
            else if (e0 != t) { homo = false; break; }
          }
          if (!homo) break;
        }
        if (homo) ++nhomo_arity;
        if (getenv("IFA_DBG_ARITYWHERE")) {
          Var *vr = v->av->var;
          fprintf(stderr, "[aritywhere] fun=%s var=%s kind=%d arities=", 
                  vr && vr->sym && vr->sym->in && vr->sym->in->name ? vr->sym->in->name : "?",
                  vr && vr->sym && vr->sym->name ? vr->sym->name : "_", (int)v->kind);
          for (CreationSet *c : v->av->out->type->sorted)
            if (c->sym == sym_tuple) fprintf(stderr, "%d,", c->vars.n);
          // ALSO the non-tuple syms in the same type: if a violation's
          // type mixes tuples with scalars/other classes, the boxing
          // problem is that mix, not the tuple arity.
          fprintf(stderr, " others=");
          for (CreationSet *c : v->av->out->type->sorted)
            if (c->sym != sym_tuple) fprintf(stderr, "%s,", c->sym && c->sym->name ? c->sym->name : "?");
          fprintf(stderr, "\n");
        }
      }
    }
    fprintf(stderr, "ARITYVIOL p=%d violations=%d with_multi_tuple=%d WITH_MIXED_ARITY=%d homogeneous=%d\n",
            analysis_pass, nviol, ntuple, narity, nhomo_arity);
  }
  // ifa/issues/074: sample the violation count HERE, at the collection
  // point -- this is the only place in the pass where it is meaningful.
  if (getenv("IFA_DBG_STAGE"))
    fprintf(stderr, "VIOL p=%d n=%d ess=%d css=%d\n", analysis_pass, fa->type_violations.set_count(), fa->ess.n,
            fa->css.n);
  if (html_telemetry_on()) {
    html_record_fa_pass(fa, analysis_pass);
  }
  pass_timer.stop();
}

// Per-contour "can this ES's own body, or anything transitively
// reachable via out_edges, raise" -- see EntrySet::can_raise (fa.h)
// for the full rationale. Seeded from Sym::direct_raise (clone-
// invariant: every ES of a Sym shares that Sym's own IF1 body, so
// the seed doesn't depend on the ES); propagated via a small,
// self-contained fixed point over fa->ess/EntrySet::out_edges,
// independent of and much cheaper than FA's own type-inference
// fixed point. Re-run fresh at the top of every pass (see
// analyze_to_convergence below) so it always reflects the CURRENT
// ES/AEdge graph -- which may still be growing early on, as
// polymorphic call sites resolve more candidates pass over pass.
// Monotonic (only ever sets bits, never clears): an under-approximate
// answer on an early pass (missing edge not yet discovered) is
// always safe -- worst case, a foldable check stays real for one
// extra pass -- and self-corrects once the edge appears, with no
// separate "did anything change" signal needed to justify another
// pass (that's already driven by extend_analysis()'s own type-graph
// convergence criteria, unrelated to and unaffected by this).
//
// WHEN it runs matters: out_edges is structural state that clear_results
// empties at the top of every pass, so a call there sees only the
// direct_raise seeds. The transitive closure has to be taken on a
// CONVERGED graph -- analyze_to_convergence does that after each pass and
// asks for another pass when a bit was added, so the handlers it makes
// reachable are walked. (It used to happen only by accident: the
// post-inlining re-analysis skipped its first reset, and that pass was
// the one place the closure saw real edges. With mid-FA inlining off,
// `try: a.index(x) except ValueError:` never caught.)
static bool compute_es_can_raise() {
  bool any = false;
  for (EntrySet *es : fa->ess) {
    if (es->can_raise) continue;
    // issues/175: seeded from what THIS contour's walk reached -- its
    // exceptional exit (`raises`, ifa/049) -- not from the Sym's `raise`
    // statements. int.__floordiv__ raises ZeroDivisionError on a zero
    // divisor; seeded from the Sym, `x // 2` counted as raising, and so did
    // every contour above it. A raise caught in its own function never
    // reaches the exit and is not counted either. A generator or coroutine
    // body does not leave by that exit -- its raise ends the body and
    // surfaces at the resume (resumes_generator below) -- so it is seeded
    // from its `raise` statements, as before.
    Sym *fs = es->fun ? es->fun->sym : nullptr;
    if (es->raises || (fs && (fs->is_generator || fs->is_async) && fs->direct_raise)) es->can_raise = 1, any = true;
  }
  bool changed = true;
  while (changed) {
    changed = false;
    // issues/175: a generator body's exception leaves through whatever
    // resumes it (IFACallbacks::resumes_generator), which has no edge to it.
    bool gen_raises = false;
    for (EntrySet *es : fa->ess)
      if (es->can_raise && es->fun && es->fun->sym && es->fun->sym->is_generator) gen_raises = true;
    for (EntrySet *es : fa->ess) {
      if (es->can_raise) continue;
      if (gen_raises && es->fun && if1->callback && if1->callback->resumes_generator(es->fun)) {
        es->can_raise = 1;
        changed = any = true;
        continue;
      }
      for (AEdge *e : es->out_edges) {
        if (e && e->to && e->to->can_raise) {
          es->can_raise = 1;
          changed = any = true;
          break;
        }
      }
    }
  }
  return any;
}

// ifa/issues/039, the `safe` environment: substitute a typed zero for
// the phi operands that mark "control reached this merge without ever
// assigning the variable" (marked by mark_unbound_phi_operands,
// optimize/ssu.cc).
//
// It has to happen HERE, between passes, because the zero's type is the
// merged type, and that is exactly what the pass just computed. Pass 1
// gives the marked operand nothing, so the merge carries only the
// assigning paths' type; this reads that off, rewrites the operand to a
// constant of it, and asks for another pass. From then on the operand is
// an ordinary constant and this is a no-op, so the loop settles.
//
// Between-pass IF1 rewriting is sound because analyze_to_convergence
// clears every Var, contour and edge before EVERY pass (ifa/issues/098),
// so the next pass rebuilds all constraints from the rewritten code. It
// is also why this is not a flow edge or an update_gen: a snapshot taken
// during one pass can be lost on the final one, whereas rewritten IF1 is
// re-read every pass by construction.
static Sym *unbound_fill_constant(Var *lval) {
  Vec<CreationSet *> css;
  for (int i = 0; i < lval->avars.n; i++)
    if (lval->avars[i].key && lval->avars[i].value) css.set_union(*lval->avars[i].value->out);
  Sym *basic = nullptr;
  for (CreationSet *cs : css) {
    if (!cs || !cs->sym) continue;
    Sym *t = cs->sym->is_constant ? cs->sym->type : cs->sym;
    if (!t) return nullptr;
    // ifa's own zero is the zero of a NUMBER. Anything else -- a
    // record, a string, a closure -- has no language-neutral zero, so
    // ifa declines rather than inventing one; that fill is the
    // frontend's to supply (IFACallbacks).
    if (t->num_kind != IF1_NUM_KIND_INT && t->num_kind != IF1_NUM_KIND_UINT && t->num_kind != IF1_NUM_KIND_FLOAT)
      return nullptr;
    if (basic && basic != t) return nullptr;  // more than one, no single zero
    basic = t;
  }
  if (!basic) return nullptr;
  return if1_const(if1, basic, basic->num_kind == IF1_NUM_KIND_FLOAT ? "0.0" : "0");
}




static bool apply_unbound_fills() {
  if (!fauto_init_unbound) return false;
  bool changed = false;
  for (Fun *f : fa->funs) {
    if (!f->entry) continue;
    Vec<PNode *> nodes;
    f->collect_PNodes(nodes);
    for (PNode *p : nodes)
      for (PNode *ph : p->phi) {
        if (!ph->lvals.n || !ph->lvals[0]) continue;
        for (int i = 0; i < ph->rvals.n; i++) {
          Var *v = ph->rvals.v[i];
          if (!v || !v->is_unbound_fill) continue;
          Sym *z = unbound_fill_constant(ph->lvals[0]);
          if (getenv("IFA_DBG_UNBOUND_FILL"))
            fprintf(stderr, "UNBOUND_FILL %s: operand %d -> %s\n", f->sym->name ? f->sym->name : "?", i,
                    z ? (z->type && z->type->name ? z->type->name : "const") : "DECLINED");
          if (!z) continue;  // no zero for this type; leave the path as it was
          Var *zv = z->var ? z->var : (z->var = new Var(z));
          ph->rvals.v[i] = zv;
          // A constant only acquires its value through fa_Vars ->
          // add_var_constraint, and collect_Vars_PNodes builds that list
          // ONCE per Fun (fa_collected), long before this runs. A
          // constant introduced here is therefore invisible unless it is
          // registered by hand -- it contributes bottom, the merge stays
          // a single value, and the function folds exactly as it did
          // before the fill. That failure is silent and type-dependent:
          // `0` is usually already in the program from somewhere else,
          // so int cases appeared to work while float ones did not.
          if (f->fa_collected) {
            if (!f->fa_all_Vars.in(zv)) {
              f->fa_all_Vars.add(zv);
              qsort_by_id(f->fa_all_Vars);  // keep the id order the rest of FA assumes
            }
            if (is_fa_Var(zv) && !f->fa_Vars.in(zv)) f->fa_Vars.add(zv);
          }
          changed = true;
        }
      }
  }
  if (changed && getenv("IFA_DBG_UNBOUND_FILL")) fprintf(stderr, "UNBOUND_FILL: substituted typed zeros\n");
  return changed;
}

// ifa/issues/129 step 1: the DEMAND RATIO -- one number for the goal
// statement in CLAUDE.md, emitted once per converged analysis so a corpus
// sweep can carry it (corpus_sweep.sh reads this line).
//
//   container_cs  container CreationSets the analysis ended with
//   shapes        the content class-sets those CSs stand for, MERGED across
//                 the element channel and every position -- the contour
//                 count shedskin's one-tvar identity (`ifa_class_types`)
//                 would produce
//   pshapes       the same, but position-sensitive: record identity, where
//                 arity and field order count
//   ratio         container_cs / shapes -- the over-discrimination factor,
//                 1.0 being demand-driven and higher being splitting driven
//                 by structure (ifa/issues/128)
//   pratio        container_cs / pshapes -- the same factor under the
//                 strictest identity any demand-driven scheme could want,
//                 so `pratio > 1` is splitting NO identity justifies
//
// Two ratios because a container's content lives in two channels and the
// right identity for pyc is somewhere between them; see element_census().
// `ess`/`css` are here because a change that improves the ratio by
// splitting MORE somewhere else is not an improvement, and reading the
// ratio alone would hide that.
// ifa/131 step 1: how often does the constant cap-strip lose a distinction
// that distinct creation points disagreed on?
//
// type_cannonicalize keeps constants only while there are at most
// num_constants_per_variable of them (1, fa.h:829); past that it rebuilds
// the type from their BASE types (fa.cc:1022) and they are gone -- with no
// violation, no warning and no stage. It takes a bare AType and has no
// AVar, so the attribution has to be read where the constants land.
//
// For each CreationSet field, compare what the WRITERS carry against what
// the field kept. A writer holding a single constant keeps it (one is
// within the cap), so a field whose backward sources hold two or more
// distinct constants while it kept fewer has been stripped. Whether that
// strip was separable is then just: did they come from more than one
// writer?
//
//   multi -- two or more writers disagree, so a demand split could recover
//            it. This is `empty_list_print`: `[2, 3]` and `[]` write 2 and
//            0 to one `list` CS's length under PYC_CSDCPA1.
//   same  -- one writer, many constants: UNKNOWN ARITY. Nothing to split,
//            and the strip is the right answer.
//
// Probe only. READ-ONLY on the element channel for the reason
// element_census records: get_element_avar CREATES the AVar and sets
// added_element_var, which gates numeric coercion, so a probe that called
// it would mutate the analysis it is measuring.
void constant_strip_census(int &nstrip, int &nmulti, int &nsame) {
  nstrip = nmulti = nsame = 0;
  auto probe = [&](AVar *av) {
    if (!av || !av->out || !av->out->type) return;
    std::set<Sym *> arriving;
    int srcs = 0;
    for (AVar *x : av->backward)
      if (x && x->out && x->out->type) {
        bool had = false;
        for (CreationSet *c : x->out->type->sorted)
          if (c && c->sym && c->sym->is_constant) {
            arriving.insert(c->sym);
            had = true;
          }
        if (had) ++srcs;
      }
    if (arriving.size() < 2) return;  // the cap could not have dropped anything
    size_t kept = 0;
    for (CreationSet *c : av->out->type->sorted)
      if (c && c->sym && c->sym->is_constant) ++kept;
    if (kept >= arriving.size()) return;  // nothing was lost
    ++nstrip;
    if (srcs > 1)
      ++nmulti;
    else
      ++nsame;
  };
  for (CreationSet *cs : fa->css)
    if (cs) {
      for (AVar *a : cs->vars) probe(a);
      if (cs->added_element_var && cs->sym && cs->sym->element) probe(unique_AVar(cs->sym->element->var, cs));
    }
}




// ifa/207: rounds of the worklist loop, for PYC_DBG_WORK.
static long fa_rounds = 0;
static long fa_rounds_total() { return fa_rounds; }

static void analyze_to_convergence() {
  // ifa/issues/098: the per-pass reset belongs here, unconditionally,
  // for two reasons. (1) Every pass must start from bottom, whether the
  // splitter or the frontend's reanalyze() asked for it -- the old
  // placement (extend_analysis, gated on `analyze_again`) skipped the
  // reset entirely for reanalyze()-driven passes. (2) This is the only
  // place that can reset without destroying the result: when the loop
  // exits, the converged state must still be there for clone/codegen,
  // so the reset has to happen BEFORE a pass, never after one.
  // `analysis_pass == 0` has nothing to reset (initialize() just built
  // the world), and clearing there would drop the seeded globals.
  bool first_pass = true;
  bool loop_again = false;  // ifa/issues/055
  bool arity_flipped = false;  // ifa/197
  bool raise_flipped = false;  // issues/175
  do {
    // ifa/issues/111 M3: clear only the closure the last pass
    // invalidated, when that is armed and enabled. Falls back to the
    // full reset whenever it declines -- including the first pass,
    // which has no predecessor state to preserve.
    //
    // "First pass" means first of the WHOLE analysis, not of this call.
    // analyze() calls this a second time after mid-FA inlining
    // (ifa_fa_inline, on by default in pyc), and that call's first pass
    // used to skip the reset and start from the previous convergence's
    // values. Those values were derived before the last pass's splits,
    // and a monotone pass can only add to them: `bool.__pyc_to_bool__`
    // shared by True and False callers answered `bool`, the per-constant
    // split that should have given `False` landed, and the stale `bool`
    // still kept an `if isinstance(x, bool):` arm live in a contour where
    // x is a str -- its narrowed `x` then reported "has no type".
    // ifa/197 item 1: a CreationSet losing its static arity (make_kind,
    // prim_make) changes no AType, so the sends this pass already
    // dispatched on the old arity are not re-enqueued and keep a stale
    // target. On the last pass that reached codegen and aborted at run time
    // ("arity dispatch: no branch matched"). A pass whose epoch moved is
    // therefore never the last, and the next one starts from a full reset,
    // so every send dispatches with the flag already set (the match cache
    // keys on the epoch, pattern.cc).
    if (arity_flipped) fa_selective_armed = false;
    // issues/175: an EntrySet gained can_raise. An exception check after a
    // call into it was folded to "no exception" in the contours a selective
    // reset would keep; those values are only ever widened, never re-asked,
    // so the pass after the bit grows starts from bottom everywhere.
    if (raise_flipped) fa_selective_armed = false;
    ++mc_pass_epoch;
    if (mc_evict_k < 0) mc_evict_k = getenv("PYC_MC_EVICT") ? atoi(getenv("PYC_MC_EVICT")) : 2;
    mc_evicted = 0;
    if ((!first_pass || analysis_pass > 0) && !clear_results_selective()) clear_results();
    if (mc_evict_k > 0 && getenv("PYC_DBG_HEAPLIVE"))
      fprintf(stderr, "MCEVICT e=%d dropped=%ld\n", mc_pass_epoch, mc_evicted);
    first_pass = false;
    int arity_epoch_at_start = dispatch_arity_epoch;
    compute_es_can_raise();
    repeated_reads.clear();  // issues/196: re-recorded by this pass's walk
    initialize_pass();
    // The top edge is enqueued even under selective invalidation, and
    // that is deliberate. Skipping it (seeding only the affected edges)
    // leaves the STRUCTURE unrebuilt -- fa->ess, es->out_edges,
    // es->creates are all repopulated by this traversal -- and
    // build_call_dominators then walked a call graph with null nodes
    // and segfaulted (optimize/dom.cc:19).
    //
    // The saving does not come from skipping the walk. It comes from
    // what the walk finds already done: a preserved ES keeps its
    // live_pnodes, so add_es_constraints is a no-op for it, and its
    // AVars keep last pass's values, so update_in changes nothing and
    // propagate_out_change never fires. Re-walking a settled contour is
    // the cheap part -- hq2x pass 15 walked ~30 000 AVars with 79 dirty
    // in 0.081s.
    fa->edge_worklist.enqueue(fa->top_edge);
    for (AEdge *e : fa->export_edges)  // ifa/issues/212
      if (!e->in_edge_worklist) e->in_edge_worklist = 1, fa->edge_worklist.enqueue(e);
    // ifa/186: an AVar whose `out` changes is queued, and pushes whatever
    // `out` is by then to its `forward` set once the edges drain, ahead of
    // the sends. Pushing every change at once re-walked the whole
    // downstream graph for each CreationSet a growing union gained:
    // othello3's pass 1 made 105M out-changes that way and 1.85M this way.
    fa->defer_flow = true;
    while (fa->edge_worklist.head || fa->send_worklist.head || fa->flow_worklist.head ||
           fa->es_worklist.head) {
      ++fa_rounds;
      if (getenv("IFA_DBG_CLASSPART") && !(fa_rounds % 1000))
        fprintf(stderr, "[rounds] p=%d rounds=%ld ess=%d\n", analysis_pass, (long)fa_rounds, fa->all_entry_sets.n);
      while (AEdge *e = fa->edge_worklist.pop()) {
        e->in_edge_worklist = 0;
        ++census.work_edges;  // ifa/111 probe
        analyze_edge(e);
      }
      while (AVar *v = fa->flow_worklist.pop()) {
        v->in_flow_worklist = 0;
        push_forward(v);
      }
      while (AVar *send = fa->send_worklist.pop()) {
        send->in_send_worklist = 0;
        ++census.work_sends;  // ifa/111 probe
        add_send_edges_pnode(send->var->def, (EntrySet *)send->contour);
      }
      while (EntrySet *es = fa->es_worklist.pop()) {
        es->in_es_worklist = 0;
        ++census.work_escons;  // ifa/111 probe
        add_es_constraints(es);
      }
    }
    fa->defer_flow = false;
    int pass_before_extend = analysis_pass;
    complete_pass();
    arity_flipped = dispatch_arity_epoch != arity_epoch_at_start;
    bool raise_grew = compute_es_can_raise();  // on the converged graph; see its comment
    raise_flipped = raise_grew;
    dbg_dump_contours(analysis_pass);  // ifa/issues/055
    // The pass cap bounds the WHOLE loop, including passes kept
    // alive only by reanalyze() (issue 033): with the splitter
    // suppressed by the sticky stall guard, extend_analysis returns
    // 0 but a frontend annotator that never quiesces could
    // otherwise drive flow passes forever.
    // ifa/issues/055: which of the three actually asks for another pass?
    {
      // ifa/issues/055 experiment A (PYC_PROMOTE_FIRST): drive the
      // frontend repair to a FIXED POINT before any splitting. By
      // default extend_analysis() runs first and short-circuits
      // reanalyze, so splitting interleaves with promotion and each
      // promotion re-perturbs contours the splitter had just settled.
      // DEFAULT 2 since ifa/issues/055. By default extend_analysis()
      // ran first and short-circuited reanalyze, so splitting
      // interleaved with the frontend's repair and every promotion
      // re-perturbed contours the splitter had just settled -- measured
      // on plcfrs's 36-line repro as violations settling at 44, being
      // multiplied to 325 by a 2-field promotion, and never recovering
      // their best before the stall guard stopped the analysis.
      //
      // Mode 2 orders it structural-repair -> splitting -> type-reading
      // repair (ifa_reanalyze_phase). Mode 1, which moves ALL of
      // reanalyze early, is wrong: pyc's numeric-confluence coercion
      // reads CONVERGED types, and running it before splitting breaks 11
      // tests, all EXEC and all numeric (bool_ordering,
      // modulo_float_and_sign, minmax_3arg, sum_start_arg,
      // mixed_numeric_field). Structural repair wants to be early; the
      // type-reading half must stay late.
      //
      //   plcfrs   stall at 37 passes, 4993 violations -> CONVERGES,
      //            and now COMPILES
      //   corpus   67 of 77 -> 71 of 77, zero losses: plcfrs, quameon,
      //            rdb and sunfish gained
      //   suite    298 passed / 0 failed, unchanged, both backends
      //
      // Getting here needed four codegen/FA fixes for latent bugs this
      // reordering exposed: the record_args_rets arity crash, sparse
      // struct field numbering, the zero-element tuple cast, and the
      // voidish coerce. All are on the default path and stand on their
      // own.
      static int promote_first = -1;
      if (promote_first < 0) promote_first = getenv("PYC_PROMOTE_FIRST") ? atoi(getenv("PYC_PROMOTE_FIRST")) : 2;
      int ext = 0, rea = 0, fil = 0;
      if (promote_first >= 2) {
        // Structural repair to a fixed point first, splitting next, and
        // the type-reading half of the repair last -- where it has
        // always been.
        ifa_reanalyze_phase = 1;
        rea = if1->callback->reanalyze(fa->type_violations) ? 1 : 0;
        ifa_reanalyze_phase = 0;
        if (!rea) {
          ext = extend_analysis();
          if (!ext) {
            ifa_reanalyze_phase = 2;
            rea = if1->callback->reanalyze(fa->type_violations) ? 1 : 0;
            ifa_reanalyze_phase = 0;
          }
        }
      } else if (promote_first) {
        rea = if1->callback->reanalyze(fa->type_violations) ? 1 : 0;
        if (!rea) ext = extend_analysis();
      } else {
        ext = extend_analysis();
        if (!ext) rea = if1->callback->reanalyze(fa->type_violations) ? 1 : 0;
      }
      if (!ext && !rea) fil = apply_unbound_fills() ? 1 : 0;
      int ret = 0;
      // issues/128: a promoted field that the converged types no longer
      // write is withdrawn. Narrowing, so it runs only at a fixed point.
      // (The CSELEM resplit and rejoin that ran after it were deleted with
      // PYC_CSELEM, ifa/146.)
      if (!ext && !rea && !fil) ret = if1->callback->retract_derived_state() ? 1 : 0;
      // ifa/191: at a fixed point, a None store no read can observe before its
      // overwrite is recorded and stops flowing into the field (overwrite.cc).
      int ow = 0;
      if (!ext && !rea && !fil && !ret) ow = decide_overwritten_stores();
      fa->last_pass_reanalyze = (rea != 0);
      if (getenv("PYC_DBG_STAGEDELTA"))
        fprintf(stderr, "PASSEND p=%d extend=%d reanalyze=%d fills=%d retract=%d arity=%d viol=%d\n",
                analysis_pass, ext, rea, fil, ret, arity_flipped ? 1 : 0, fa->type_violations.set_count());
      // issues/196 probe: PYC_DBG_VIOLLOC=N -- when a pass ends with more than
      // N violations, a histogram of where they are (function, file:line,
      // kind), largest first, and the smallest type each place holds.
      dbg_matchcost_report();
      dbg_heaplive_report();
      // ... and PYC_DBG_NEWFUNS=1: the live function count each pass, and
      // the functions with an EntrySet now that had none the pass before.
      if (getenv("PYC_DBG_NEWFUNS")) {
        static Vec<Fun *> prev;
        Vec<Fun *> now;
        for (EntrySet *e : fa->ess) if (e && e->fun) now.set_add(e->fun);
        int added = 0;
        for (Fun *f : now) if (f && !prev.set_in(f)) added++;
        fprintf(stderr, "NEWFUNS p=%d live=%d new=%d\n", analysis_pass, now.set_count(), added);
        if (prev.n && added)
          for (Fun *f : now) if (f && !prev.set_in(f))
            fprintf(stderr, "  NEWFUN %s %s:%d\n", f->sym && f->sym->name ? f->sym->name : "?",
                    f->sym && f->sym->ast && f->sym->ast->pathname() ? f->sym->ast->pathname() : "?",
                    f->sym && f->sym->ast ? f->sym->ast->line() : 0);
        prev.move(now);
      }
      if (cchar *vl = getenv("PYC_DBG_VIOLLOC")) {
        int lim = atoi(vl);
        if (fa->type_violations.set_count() > lim) {
          std::map<std::string, std::pair<int, int>> hist;  // key -> (count, min type size)
          for (ATypeViolation *v : fa->type_violations) if (v && v->av) {
            EntrySet *ves = v->av->contour_is_entry_set && v->av->contour != GLOBAL_CONTOUR ? (EntrySet *)v->av->contour : nullptr;
            Sym *vs = v->av->var ? v->av->var->sym : nullptr;
            char key[512];
            snprintf(key, sizeof(key), "%s %s:%d kind=%d",
                     ves && ves->fun && ves->fun->sym && ves->fun->sym->name ? ves->fun->sym->name : "(global)",
                     vs && vs->ast && vs->ast->pathname() ? vs->ast->pathname() : "?", vs && vs->ast ? vs->ast->line() : 0,
                     (int)v->kind);
            int sz = v->av->out && v->av->out->type ? v->av->out->type->sorted.n : -1;
            auto &h = hist[key];
            if (!h.first || sz < h.second) h.second = sz;
            h.first++;
          }
          std::vector<std::pair<int, std::string>> order;
          for (auto &kv : hist) order.push_back({kv.second.first, kv.first});
          std::sort(order.rbegin(), order.rend());
          fprintf(stderr, "VIOLLOC p=%d total=%d places=%d\n", analysis_pass, fa->type_violations.set_count(), (int)order.size());
          for (int i = 0; i < (int)order.size() && i < 60; i++)
            fprintf(stderr, "  VIOLLOC %5d mintype=%d %s\n", order[i].first, hist[order[i].second].second, order[i].second.c_str());
        }
      }
      if (html_telemetry_on()) {
        html_finalize_fa_pass(fa, pass_before_extend);
      }
      loop_again = (ext || rea || fil || ret || ow || raise_grew || arity_flipped);
      // ifa/234: extend_analysis settles when it stops past the cap. A split made ON
      // the last allowed pass is stopped by the loop condition below
      // instead, and needs the settling pass just as much: without it a
      // call kept its edge to a contour nothing had analyzed, and clone()
      // sent it to another contour's body (a wrong answer, silently).
      if (ext && !settle_pass_pending && analysis_pass > fa->pass_limit) {
        fa->pass_limit_hit = true;
        settle_pass_pending = true;
      }
      // issues/196: at quiescence, a repeated read narrowed on a receiver
      // that is not tuple-only is disabled and the analysis runs again.
      // Asked only here: mid-analysis a receiver can hold a start-merged
      // CreationSet's union, and disabling on that would be deciding on
      // transient types (ifa/170). Until then the restriction only removes
      // None from a value, so it can hide a demand, never make one; the
      // pass after a disable re-derives without it.
      if (!loop_again && verify_repeated_reads()) loop_again = true;
    }
  } while (loop_again && (analysis_pass <= fa->pass_limit || settle_pass_pending));
  if (getenv("PYC_DBG_OSC"))
    fprintf(stderr, "OSC final_pass=%d pass_limit_hit=%d violations=%d ess=%d css=%d selective=%d\n", analysis_pass,
            fa->pass_limit_hit ? 1 : 0, fa->type_violations.set_count(), fa->ess.n, fa->css.n, ifa_selective);
  report_demand_ratio();
}

int FA::analyze(Fun *top) {
  ::fa = this;
  dbg_log_from_pass();
  // ifa/issues/074: the stall guard SUPPRESSES the splitter for the rest
  // of the run once it fires, so its limit decides whether a program is
  // "non-convergent" or merely slow. Overridable so that can be measured.
  // ifa/issues/111: read here, beside the other FA loop knobs, so the
  // differential harness can flip it per run without a rebuild. M2:
  // the flag exists and is reported; it changes nothing until M3.
  if (cchar *sv = getenv("IFA_SELECTIVE")) ifa_selective = atoi(sv);
  if (cchar *sl = getenv("IFA_STALL_LIMIT")) stall_limit = atoi(sl);
  if (cchar *nl = getenv("IFA_NONIMPROVE_LIMIT")) nonimprove_limit = atoi(nl);
  class_partition_demand.clear();  // pyc issues/225: decisions of this analysis only
  stall_reached_funs.clear();      // pyc issues/225: the stall guard's reached set
  bt_noms_set_this.clear();        // pyc issues/225: the nominations, per analysis
  bt_noms_set_last.clear();
  bt_noms_plateau.clear();
  bt_noms_prev_v = -1;
  // Probe: cap the outer loop lower, to inspect a run that never ends.
  if (cchar *pl = getenv("IFA_PASS_LIMIT")) pass_limit = atoi(pl);
  if (!global_es) {
    // The distinguished global contour (see GLOBAL_CONTOUR in
    // fa.h). A real EntrySet so `(EntrySet *)contour` derefs on
    // global AVars are safe; in_es_worklist stays permanently 1
    // so no worklist ever picks it up (it has no edges/pnodes to
    // analyze); not registered in fa->ess so clone/equivalence
    // passes never see it.
    global_es = new EntrySet(top);
    global_es->in_es_worklist = 1;
  }
  initialize();
  top_edge = make_top_edge(top);
  for (Fun *f : pdb->funs)
    if (f->sym->export_name) make_export_edge(f);
  analyze_to_convergence();
  // Experimental: mid-FA inlining (issue 026 followup).
  // After first convergence, run simple_inlining to fold
  // identity-fun wrappers (e.g. type-specialized
  // __pyc_to_bool__), then reset per-ES live-pnode caches
  // and re-converge so FA's second pass sees the cleaner
  // IR.  Gated on `ifa_fa_inline`, default ON (common/fail.h;
  // `pyc --fa-inline=0` turns it off). simple_inlining also runs
  // post-FA via ifa_optimize() either way.
  if (ifa_fa_inline) {
    mark_live_funs(this);
    simple_inlining(this);
    // Stale constraint state: inlining marked some PNodes
    // dead and possibly added new ones.  Drop each ES's
    // live_pnodes set; add_es_constraints repopulates it
    // on the next pass.  AVars on Vars survive (Vars are
    // stable across inlining), so flow info already
    // computed isn't lost — the second pass re-derives
    // constraints for the new shape and converges from
    // there.
    for (EntrySet *es : ess) {
      es->live_pnodes.clear();
      es->returns = 0;
      es->raises = 0;
    }
    recollect_Vars_PNodes();
    type_violations.clear();
    analyze_to_convergence();
  }
  // Issue 029 step 1: identify polymorphic confluences for
  // future fat-pointer codegen.  No effect on this pass yet
  // (just sets the AVar bit + optional debug dump).
  mark_fat_avars();
  set_void_lub_types_to_void();
  remove_unused_closures();
  if1->callback->report_analysis_errors(type_violations);
  if (show_violation_output) show_violations(fa, stderr);
  if (show_violation_output && fruntime_errors) show_numeric_coercions(fa, stderr);
  // ifa/102: convert_NOTYPE_to_void, which set every remaining bottom AVar
  // to void under fruntime_errors, is gone. A live NOTYPE is a fatal
  // violation (strictviol, ifa/158), so what it touched was only ever dead
  // text: the 2026-11-07 census found 93,534 such AVars across the 572
  // compiling corpus and suite programs, all with a dead def and no live
  // use. Codegen reads a NOTYPE Var as an absent type (c_type's `_CG_void`),
  // as it always did under --strict, which never ran it.
  // ifa/issues/074: WHICH splitter stages this program actually demanded,
  // in cascade order, once for the whole analysis. Deliberately a SET and
  // not per-pass counts -- the counts move with every FA change, but "did
  // this program need the setter splitter at all" is a stable, meaningful
  // property of the program, and is what tests/splitter_*.py pin.
  // ifa/issues/074: the one stable bit a convergence test can assert.
  // PYC_DBG_OSC's line carries pass counts and contour totals, which move
  // with every FA change; "did the analysis reach a fixed point" does
  // not, and is the actual property under test. See
  // tests/deepcopy_recursive_nested_growth.py.
  if (getenv("PYC_DBG_CONVERGED")) fprintf(stderr, "CONVERGED=%d\n", pass_limit_hit ? 0 : 1);
  if (getenv("IFA_DBG_ESDEMAND"))  // ifa/157 step 1/2
    fprintf(stderr, "ESDEMAND demanded=%ld ->formal=%ld no_formal=%ld (of which the contour HAD formals: %ld) not_demanded=%ld\n",
            census.ed_seen, census.ed_formal, census.ed_no_formal, census.ed_had_formals, census.ed_not_demanded);
  // ifa/157: of the AVars whose CONVERGED type is an irrepresentable union,
  // how many did the edge-triggered confluence test flag? `unflagged` is the
  // blindness the level question would close -- and closing it was measured
  // to buy nothing; see the note at conflevel_probe.
  if (conflevel_probe())
    fprintf(stderr, "CONFLEVEL flagged=%d unflagged=%d\n", census.cl_flagged, census.cl_unflagged);
  if (getenv("PYC_DBG_STAGES")) {
    fprintf(stderr, "STAGES:");
    for (int i = 0; i < kNumFAPassStages; i++)
      if (stage_progress_count[i]) fprintf(stderr, " %s", kStageName[i]);
    fprintf(stderr, "\n");
  }
  // issues/018: BOXING is fatal regardless of permissive mode -- see
  // the severity note in show_violations. Boxing the value is
  // deliberately NOT an option here (project decision), so a mixed
  // basic-type union cannot be represented at all and refusing is the
  // only honest answer.
  int n_fatal = 0;
  for (ATypeViolation *v : type_violations)
    if (v && (strictviol_enabled() ? v->kind != ATypeViolation_kind::MAYBE_UNBOUND
                                   : (v->kind == ATypeViolation_kind::BOXING ||
                                      v->kind == ATypeViolation_kind::DEFINITELY_UNBOUND)))
      ++n_fatal;  // ifa/158
  int n_advisory = 0;
  for (ATypeViolation *v : type_violations)
    if (v && v->kind == ATypeViolation_kind::MAYBE_UNBOUND) ++n_advisory;
  return ((!fruntime_errors && type_violations.set_count() > n_advisory) || n_fatal) ? -1 : 0;
}

static Var *info_var(IFAAST *a, Sym *s) {
  if (!s) s = a->symbol();
  if (!s) return 0;
  if (a && a->pnodes.n) {
    for (PNode *n : a->pnodes) {
      for (Var *v : n->lvals) if (v->sym == s) return v;
      for (Var *v : n->lvals) if (v->sym == s) return v;
      for (Var *v : n->rvals) if (v->sym == s) return v;
    }
  }
  if (s->var) return s->var;
  return 0;
}

// Given an IFAAST node and a Sym, find the Sym which
// corresponds to the concrete (post-cloning) type of the
// variable corresponding to the Sym at that IFAAST node.
Sym *type_info(IFAAST *a, Sym *s) {
  Var *v = info_var(a, s);
  if (v) return v->type;
  return 0;
}

// Given a function and an IFAAST node, return the set of
// functions which could be called from that IFAAST node.
void call_info(Fun *f, IFAAST *a, Vec<Fun *> &funs) {
  funs.clear();
  for (PNode *n : a->pnodes) {
    Vec<Fun *> *ff = f->calls.get(n);
    if (ff) funs.set_union(*ff);
  }
  funs.set_to_vec();
}

// Given a variable return the vector of constants
// which that variable could take on.
// Returns 0 for no constants or non-constant (e.g. some integer).
int constant_info(Var *v, Vec<Sym *> &constants) {
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      AVar *av = v->avars[i].value;
      for (CreationSet *cs : *av->out) if (cs) {
        if (cs->sym->constant)
          constants.set_add(cs->sym);
        else {
          constants.clear();
          return 0;
        }
      }
    }
  constants.set_to_vec();
  return constants.n;
}

Sym *constant(Sym *s) {
  if (s->constant || s->is_symbol || s->is_fun || s->type_kind) return s;
  return nullptr;
}

Sym *get_constant(Var *v) {
  if (Sym *c = constant(v->sym)) return c;
  Sym *c = nullptr;
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      Sym *cc = get_constant(v->avars[i].value);
      if (!cc || (c && c != cc))
        return nullptr;
      else
        c = cc;
    }
  return c;
}

// ifa/issues/165: the rval index of the receiver of method send `pn` to
// the single target `fn` when that receiver may be None and `fn`'s `self`
// cannot be -- i.e. dispatch dropped None from the receiver because None
// has no such method. At run time a None there is CPython's TypeError /
// AttributeError, and without a check pyc reads it as the zero value (or,
// once the callee's `self` folded to a constant, ignores it outright).
// Returns -1 otherwise. Post-clone: reads Var::type. Only pointer-shaped
// unions: a {None, scalar} receiver is refused elsewhere (issues/048).
static int nil_receiver_index(Vec<Var *> &rvals, Fun *fn) {
  if (!fn || !fn->sym || !fn->sym->self) return -1;
  MPosition np;
  np.push(1);
  for (int pi = 0; pi < fn->sym->has.n + 2; pi++) {
    MPosition *cp = cannonicalize_mposition(np);
    np.inc();
    Var *formal = fn->args.get(cp);
    if (!formal || formal->sym != fn->sym->self) continue;
    int idx = (int)Position2int(cp->pos[0]) - 1;
    if (idx < 0 || idx >= rvals.n) return -1;
    Var *actual = rvals[idx];
    Sym *at = actual ? actual->type : nullptr;
    if (!at || at->type_kind != Type_SUM) return -1;
    // issues/048: `{None, S}` for one numeric S carries a None flag, so it
    // can be tested; None beside a number in any other union cannot.
    bool nil_scalar = cg_nil_scalar(at);
    bool has_nil = false;
    for (Sym *m : at->has) {
      if (!m) continue;
      if (m == sym_nil_type) has_nil = true;
      else if (m->num_kind && !nil_scalar) return -1;
    }
    if (!has_nil) return -1;
    Sym *ft = formal->type;
    if (!ft || ft == sym_nil_type) return -1;
    if (ft->type_kind == Type_SUM)
      for (Sym *m : ft->has) if (m == sym_nil_type) return -1;
    return idx;
  }
  return -1;
}

int nil_receiver_rval(PNode *pn, Fun *fn) { return pn ? nil_receiver_index(pn->rvals, fn) : -1; }

// ifa/issues/184: the receiver Var for nil_receiver_rval's check, in
// either shape the send can have. A method call `x.m(k)` is lowered as a
// closure call `[closure, k]` whose closure is the `period` prim `x.m`;
// only the inliner (simple_closure_call) rewrites it to the direct send
// `[m, x, k]` that nil_receiver_rval reads. DCE runs BEFORE that rewrite,
// so it saw `k` in self's position, never kept `x` live, and when the
// callee ignores `self` the receiver load was deleted -- codegen then had
// no value to test, and `x.m(1)` with `x` None printed the method's
// result. This looks through the closure to the period's receiver, with
// the same rvals mapping the inliner's rewrite uses.
// pyc issues/225: the rvals of send `pn` in the direct shape `[m, x, k...]`,
// looking through a bound-method closure `[x.m, k...]` as nil_receiver_var
// does; a send already direct is copied as it is.
void direct_send_rvals(PNode *pn, Vec<Var *> &out) {
  out.clear();
  if (!pn) return;
  Var *v = pn->rvals.n ? pn->rvals[0] : nullptr;
  PNode *d = v ? v->def : nullptr;
  while (d && d->code && d->code->kind == Code_MOVE && d->lvals.n && d->lvals[0] == v && d->rvals.n) {
    v = d->rvals[0];
    d = v->def;
  }
  if (d && d->prim && d->prim->index == P_prim_period && d->rvals.n >= 4) {
    out.add(d->rvals[3]);
    out.add(d->rvals[1]);
    for (int i = 1; i < pn->rvals.n; i++) out.add(pn->rvals[i]);
    return;
  }
  out.copy(pn->rvals);
}

Var *nil_receiver_var(PNode *pn, Fun *fn) {
  if (!pn) return nullptr;
  int idx = nil_receiver_index(pn->rvals, fn);
  if (idx >= 0) return pn->rvals[idx];
  if (!pn->rvals.n || !pn->rvals[0]) return nullptr;
  Var *v = pn->rvals[0];
  PNode *d = v->def;
  while (d && d->code && d->code->kind == Code_MOVE && d->lvals.n && d->lvals[0] == v && d->rvals.n) {
    v = d->rvals[0];
    d = v->def;
  }
  if (!d || !d->prim || d->prim->index != P_prim_period || d->rvals.n < 4) return nullptr;
  Vec<Var *> direct;
  direct.add(d->rvals[3]);
  direct.add(d->rvals[1]);
  for (int i = 1; i < pn->rvals.n; i++) direct.add(pn->rvals[i]);
  idx = nil_receiver_index(direct, fn);
  return idx >= 0 ? direct[idx] : nullptr;
}

// ifa/issues/184: the receiver of attribute read `pn` (a P_prim_period,
// `x.name`) when that read can find None: the receiver may be None, it is
// otherwise an object (not a scalar -- {None, scalar} is refused
// elsewhere, issues/048), and None itself has no member `name`. CPython
// raises AttributeError at the read; FA's period transfer function simply
// finds nothing on the None CreationSet, so nothing in the analysis says
// so. Asked the same way that transfer function asks it -- the None
// CreationSet's var_map, per selector -- so None's real members
// (`__str__`, `__eq__`, ...) are never checked. Returns null otherwise.
Var *nil_period_receiver(PNode *pn, cchar **selector) {
  if (selector) *selector = nullptr;
  if (!pn || !pn->prim || pn->rvals.n < 4) return nullptr;
  // pyc issues/262: a store (`x.name = v`) too. None has no attribute to set.
  bool store = pn->prim->index == P_prim_setter;
  if (!store && pn->prim->index != P_prim_period) return nullptr;
  Var *recv = pn->rvals[1], *sel = pn->rvals[3];
  if (!recv || !sel) return nullptr;
  Vec<CreationSet *> nils;
  bool has_obj = false;
  form_AVarMapElem(x, recv->avars) if (x->value && x->value->out)
    for (CreationSet *cs : x->value->out->sorted) {
      if (!cs || !cs->sym) continue;
      if (cs->sym->type == sym_nil_type) nils.set_add(cs);
      else if (cs->sym->type && cs->sym->type->num_kind) return nullptr;
      else has_obj = true;
    }
  if (!nils.n || (!has_obj && !store)) return nullptr;
  cchar *name = nullptr;
  form_AVarMapElem(x, sel->avars) if (x->value && x->value->out)
    for (CreationSet *scs : x->value->out->sorted) {
      if (!scs || !scs->sym) continue;
      cchar *nm = scs->sym->name ? scs->sym->name : scs->sym->constant ? scs->sym->constant : scs->sym->imm.v_string;
      if (!nm) return nullptr;
      if (!store) for (CreationSet *n : nils) if (n && n->var_map.get(nm)) return nullptr;
      name = nm;
    }
  if (!name && sel->sym && sel->sym->is_symbol) name = sel->sym->name;
  if (!name) return nullptr;
  if (selector) *selector = name;
  return recv;
}

Sym *get_constant(AVar *av) {
  Sym *c = nullptr;
  for (CreationSet *cs : *av->out) if (cs) {
    if (cs->sym->constant || cs->sym->is_meta_type) {
      if (c && c != cs->sym) return nullptr;
      c = cs->sym;
    } else
      return nullptr;
  }
  return c;
}

// Given an IFAAST node and a Sym, find the set of
// constants which could arrive at that point.
// make sure that there is not some dominating
// non-constant type.
int constant_info(IFAAST *a, Vec<Sym *> &constants, Sym *s) {
  constants.clear();
  Var *v = info_var(a, s);
  if (v) return constant_info(v, constants);
  return 0;
}

int symbol_info(Var *v, Vec<Sym *> &symbols) {
  for (int i = 0; i < v->avars.n; i++)
    if (v->avars[i].key) {
      AVar *av = v->avars[i].value;
      for (CreationSet *cs : *av->out) if (cs) {
        if (cs->sym->is_symbol)
          symbols.set_add(cs->sym);
        else {
          symbols.clear();
          return 0;
        }
      }
    }
  symbols.set_to_vec();
  return symbols.n;
}

void return_nil_transfer_function(PNode *pn, EntrySet *es) {
  AVar *result = make_AVar(pn->lvals[0], es);
  update_gen(result, make_abstract_type(sym_void));
}

void return_int_transfer_function(PNode *pn, EntrySet *es) {
  AVar *result = make_AVar(pn->lvals[0], es);
  update_gen(result, make_abstract_type(sym_int));
}

void return_string_transfer_function(PNode *pn, EntrySet *es) {
  AVar *result = make_AVar(pn->lvals[0], es);
  update_gen(result, make_abstract_type(sym_string));
}

void collect_types_and_globals(FA *fa, Vec<Sym *> &typesyms, Vec<Var *> &globals) {
  // collect all syms
  for (Fun *f : fa->funs) {
    if (!f->live) continue;
    Vec<Var *> vars;
    f->collect_Vars(vars);
    for (Var *v : vars) {
      if ((v->live && !v->sym->is_local && v->sym->nesting_depth != f->sym->nesting_depth + 1) || v->sym->is_symbol ||
          v->sym->is_fun)
        globals.set_add(v);
      if (v->type && v->live) typesyms.set_add(v->type);
    }
  }
  // collect type has syms
  int again = 1;
  while (again) {
    again = 0;
    Vec<Sym *> loopsyms;
    loopsyms.copy(typesyms);
    for (int i = 0; i < loopsyms.n; i++)
      if (loopsyms[i] && loopsyms.v[i]->type_kind) {
        for (Sym *s : loopsyms[i]->has) {
          // A null member is a vacant slot. The types this loop used to
          // reach never had one; the element types ifa/182 follows can.
          if (!s) continue;
          again = typesyms.set_add(s) || again;
          if (s->var && s->var->type) again = typesyms.set_add(s->var->type) || again;
          // issues/245: and a member's union, which clone may have widened to
          // `{None, int}` with no Var holding it: the same `_CG_void` as the
          // element's below.
          if (s->type && s->type->type_kind == Type_SUM) again = typesyms.set_add(s->type) || again;
        }
        // ifa/issues/182: a container's ELEMENT type is a type too. Not
        // following it left an element union no Var happened to carry out
        // of the type set, so codegen never named it and c_type() rendered
        // it `_CG_void`: a `{None, int}` list had pointer storage holding
        // ints (`mods = [3]` did not compile; pisang aborted with "list
        // element type mismatch").
        if (Sym *e = loopsyms[i]->element)
          if (e->type) again = typesyms.set_add(e->type) || again;
      }
  }
  typesyms.set_to_vec();
  globals.set_to_vec();
  // Issue 035: both sets accumulate over raw pointers, so
  // set_to_vec yields heap-layout order — and codegen numbers
  // globals (g%d) and emits type declarations in iteration order,
  // making the generated C vary between identical runs.
  qsort_by_id(typesyms);
  qsort_by_id(globals);
}

// to be called from the debugger

void pp(AVar *av) {
  printf("(AVar %d ", av->id);
  if1_dump_sym(stdout, av->var->sym);
  printf(" OUT: ");
  pp(av->out);
  printf(")\n");
}

void pp(AType *t) {
  printf("(AType %d ", t->n);
  for (CreationSet *cs : t->sorted) pp(cs);
  printf(")\n");
}

void pp(CreationSet *cs) {
  printf("(CreationSet %d ", cs->id);
  if1_dump_sym(stdout, cs->sym);
  printf(" defs: %d ", cs->defs.n);
  printf(" vars: %d ", cs->vars.n);
  printf(")\n");
}
