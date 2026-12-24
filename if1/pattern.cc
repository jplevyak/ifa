#include <string>
#include <algorithm>
#include <cmath>
#include <unordered_map>
#include <vector>
#include "ifadefs.h"

#include "pattern.h"
#include "ast.h"
#include "builtin.h"
#include "fa.h"
#include "fun.h"
#include "if1.h"
#include "log.h"
#include "pdb.h"
#include "pnode.h"
#include "var.h"

// Key to names of position variables
//  ABCD
//   A = a | f, actual or formal (MANDITORY)
//   B = c, cannonical (OPTIONAL)
//   C = p, positional (OPTIONAL)
//   D = p, position (MANDITORY)
// Examples:
//  acpp - actual, cannonical, positional position
//  acnp - actual, cannonical, named position
//  ap - actual non-cannonical, positional or named position

int pattern_match_hits = 0, pattern_match_complete = 0, pattern_matches = 0;

class PMatch : public Match {
 public:
  Map<MPosition *, MPosition *> actual_to_formal_position;
  Map<MPosition *, AVar *> actuals;
  Map<MPosition *, Sym *> formal_dispatch_types;
  // actual -> the CreationSets this candidate accepts there, point-wise and
  // including named arguments. A plain set, not an AType: it is a matching
  // temporary, never canonicalized, and an AType (sorted copy, four memo
  // maps) is ~7x the allocation; this was the largest allocator in dispatch.
  Map<MPosition *, VecCreationSet *> actual_filters;  // actual -> type, point-wise and
                                             // includes named arguments
  Map<MPosition *, MPosition *> actual_named_to_positional;
  Map<MPosition *, MPosition *> formal_to_actual_position;
  Map<MPosition *, MPosition *> order_substitutions;  // formal position -> actual position
  Vec<MPosition *> default_args;                      // formal positions
  Map<Sym *, Sym *> generic_substitutions;
  Map<MPosition *, Sym *> coercion_substitutions;   // formal position -> coercion symbol
  Map<MPosition *, Sym *> promotion_substitutions;  // formal position -> coercion symbol
  // formal -> the CreationSets the matched combinations put there. The
  // matching-time form of Match::formal_filters, as plain sets: cache_copy
  // canonicalizes them into the Match it returns. An AType per position here
  // was garbage the moment cache_copy replaced it.
  Map<MPosition *, VecCreationSet *> formal_sets;

  Match *cache_copy();

  PMatch(Fun *afun) : Match(afun) {}
  void reset(Fun *afun) {
    fun = afun;
    is_partial = 0;
    formal_filters.clear();
    visibility_points.clear();
    actual_to_formal_position.clear();
    actuals.clear();
    formal_dispatch_types.clear();
    actual_filters.clear();
    actual_named_to_positional.clear();
    formal_to_actual_position.clear();
    order_substitutions.clear();
    default_args.clear();
    generic_substitutions.clear();
    coercion_substitutions.clear();
    promotion_substitutions.clear();
    formal_sets.clear();
  }
};

// PMatches are matching temporaries: one per candidate per match, ~650
// bytes of maps, and nothing keeps one after the match (cache_copy copies
// what the result needs; the wrapper caches copy their keys; the wrapper
// callbacks only read). A Matcher returns its PMatches here when it is
// destroyed, and new_PMatch reuses them, instead of leaving them for the
// collector.
static Vec<PMatch *> pmatch_pool;
static PMatch *new_PMatch(Fun *f) {
  if (pmatch_pool.n) {
    PMatch *m = pmatch_pool.pop();
    m->reset(f);
    return m;
  }
  return new PMatch(f);
}

typedef Map<Fun *, PMatch *> PMatchMap;
typedef MapElem<MPosition *, VecCreationSet *> MapElemMPositionVecCS;
typedef MapElem<Fun *, PMatch *> PMatchElem;

class MatchCacheEntry : public Vec<Match *> {
 public:
  int is_closure;
  Partial_kind partial;
  PNode *visibility_point;
  MapMPositionAType all_args;
  // Issue 033 S4-E: the top-level args' `->out` AType pointers at
  // record time — a cheap necessary condition checked by pointer
  // compare before the full (recursive, nested-CS-var) all_args
  // validation. all_args stores exactly these ATypes at the
  // top-level positions, so a top_out mismatch implies the full
  // compare would fail; a top_out MATCH is not sufficient (a nested
  // CS var's type can change under an unchanged top-level AType),
  // which is why the full validation stays.
  Vec<AType *> top_out;
  // ifa/185: dispatch_arity_epoch when built, or -1 if no candidate had an
  // arity-constrained formal (then a lost static arity cannot change it).
  int arity_epoch = -1;
  // issues/196: the pass (mc_pass_epoch) this entry was made in and last
  // answered a lookup in; match_cache_evict drops the ones gone idle.
  int made_epoch, hit_epoch;
  // ifa/207: the flow run (standing_generation) that recorded it.
  int generation;

  MatchCacheEntry(int ais_closure, Partial_kind apartial, PNode *avp);
};

int mc_pass_epoch = 0;
extern int standing_generation;
MatchCacheEntry::MatchCacheEntry(int ais_closure, Partial_kind apartial, PNode *avp)
    : is_closure(ais_closure), partial(apartial), visibility_point(avp), made_epoch(mc_pass_epoch),
      hit_epoch(mc_pass_epoch), generation(standing_generation) {}

class StandingDispatch;  // ifa/207 step 2
// ifa/207: what the last dispatch of one argument tuple at a send saw and
// returned; see dispatch_unchanged.
class DispatchMemo : public gc {
 public:
  int generation, arity_epoch, is_closure, ret;
  Partial_kind partial;
  PNode *visibility_point;
  Vec<AVar *> args;
  Vec<AType *> outs;
  // The witness of a partial-only result; see dispatch_unchanged.
  CreationSet *witness = nullptr;
  AType *witness_fun = nullptr;
  int witness_arity_epoch = 0;
};
class MatchCache : public Vec<MatchCacheEntry *> {
 public:
  StandingDispatch *standing = nullptr;
  // ifa/208: how often this send's standing state was built and how often a
  // firing was answered from it. A send that is recorded and never used
  // (othello3: 514 648 records, 22 102 uses) stops being recorded.
  int standing_records = 0, standing_uses = 0;
  // ifa/207: the entries again, by a hash of what match_cache_hit compares
  // first (flags, visibility point, top-level argument types). A send
  // holds one entry per type state it has dispatched on, and a member read
  // (`obj.f`) dispatches once per receiver member, so othello3's sends
  // averaged 2 921 entries a lookup, scanned linearly.
  Map<void *, Vec<MatchCacheEntry *> *> index;
  Map<void *, DispatchMemo *> memo;
  // ifa/207: the last entry recorded for each argument-AVar tuple
  // (dispatch_memo_key). Within a pass that tuple's types only grow, so it is
  // the closest superset an incremental match can extend; incmatch_try looks
  // here before scanning the entries.
  Map<void *, MatchCacheEntry *> last_by_args;
  void insert(MatchCacheEntry *e);
};
static inline uint64_t mc_mix(uint64_t h, uint64_t x) {
  h ^= x + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
  return h * 1099511628211ULL;
}
static inline void *mc_key(uint64_t h) { return (void *)(uintptr_t)(h | 1); }
// Set by a dispatch that read a type below the top level of an argument (a
// pattern formal). Such a dispatch is not a function of the top-level types.
static bool dispatch_read_nested = false;

class Matcher {
 public:
  AVar *send;
  AVar *arg0;
  IFAAST *ast;
  int is_closure;
  int is_error;
  Partial_kind partial;
  PMatchMap match_map;
  Vec<Fun *> function_values;  // functions passed in directly and varargs functions
  Vec<cchar *> *top_names = nullptr;  // the top-level actuals' keyword names
  Map<MPosition *, int> mapped_positions;
  MapMPositionAType all_args;
  bool uses_dispatch_arity = false;  // ifa/185: some candidate formal had an arity constraint
  struct VerdictKeys *vk = nullptr;  // ifa/207 step 1: IFA_VERDICTKEY's per-dispatch state

  // C++'s manditory redundant declarations, tedious++
  int pattern_match_sym(Sym *, MPosition *, Vec<Fun *> *, Vec<Fun *> &, int);
  void prefilter_candidates(Vec<AVar *> &args, Vec<Fun *> **partial_matches);
  Vec<Fun *> *prefilter_admitted(AType *sel, PNode *vp, MPosition *acp, Sym *member, Vec<Fun *> *init);
  PNode *visibility_point_ = nullptr;
  void pattern_match_sym_internal(Sym *, MPosition *, Vec<Fun *> &, Vec<Sym *> &);
  Vec<Fun *> *visible_at(Sym *, MPosition *);
  void pattern_match_arg(Sym *, MPosition *, Vec<Fun *> &, Vec<Fun *> &, int);
  void build_positional_map(MPosition &, int, Vec<Fun *> **);
  void update_match_map(AVar *, CreationSet *, MPosition *, MPosition *, Vec<Fun *> &);
  void find_arg_matches(AVar *, MPosition &, MPosition *, MPosition *, Vec<Fun *> **, int, int);
  void find_all_matches(CreationSet *, Vec<AVar *> &, Vec<cchar *> &, Vec<Fun *> **, MPosition &, int);
  void find_single_match(CreationSet *, Vec<AVar *> &, Vec<Fun *> **, MPosition &, int);
  void find_best_cs_match(Vec<CreationSet *> &, MPosition &p, Vec<Fun *> &, Vec<Fun *> &, int,
                          Vec<Vec<CreationSet *> *> &cls);
  void find_best_matches(Vec<AVar *> &, Vec<CreationSet *> &, Vec<Fun *> &, MPosition &, Vec<Fun *> &, int,
                         Vec<Vec<CreationSet *> *> &cls, int iarg = 0);
  int covers_formals(Fun *, Vec<CreationSet *> &, MPosition &, int);
  void prune_uncoverable(Vec<AVar *> &args, MPosition &app, Vec<Fun *> &matches);
  PMatch *build_PMatch(Fun *, PMatch *);
  void instantiation_wrappers_and_partial_application(Vec<Fun *> &);
  Fun *build(PMatch *m, Vec<Fun *> &matches);
  int subsumes(PMatch *x, PMatch *y, MPosition &app, Vec<CreationSet *> &csargs);
  void generic_arguments(Vec<CreationSet *> &, MPosition &, Vec<Fun *> &, int);
  void set_filters(Vec<CreationSet *> &, MPosition &, Vec<Fun *> &, Vec<Vec<CreationSet *> *> &cls);
  void reverify_filters(Vec<Fun *> &);
  void cannonicalize_matches(Vec<Fun *> &, int, Partial_kind, Vec<Match *> &, PNode *, Vec<AVar *> &args);

  Matcher(AVar *send, AVar *arg0, int is_closure, Partial_kind partial);
  ~Matcher();
};

static void log_dispatch_cs_match(Matcher &matcher, Vec<CreationSet *> &csargs, MPosition &app,
                                  Vec<Fun *> &local_matches);
static void log_dispatch_matches(Matcher &matcher, Vec<PMatch *> &matches);
static void log_dispatch_funs(Matcher &matcher, Vec<Fun *> &funs);
static void vk_leaf(Matcher &matcher, Vec<CreationSet *> &csargs, Vec<Fun *> &winners);
static void vk_clear();
static int vkcollapse_mode();
static uint64_t vk_collapse_key(AVar *a, CreationSet *cs, uint64_t digest, uint64_t votes, Fun **funs, Sym **formals,
                                int n);
static inline uint64_t vk_mix(uint64_t h, uint64_t v);

static ChainHash<MPosition *, MPositionHashFuns> cannonical_mposition;
// ROADMAP 6.1: every `*args` Fun, collected in build_arg_positions.
static Vec<Fun *> varargs_funs;
static Map<Sym *, Map<MPosition *, Vec<Fun *> *> *> sym_match_cache;
// Per function, its signature wrappers by call shape ("npositional|kw|kw").
static Map<Fun *, Map<cchar *, Fun *> *> signature_cache;
static Map<Fun *, Map<cchar *, Fun *> *> call_site_default_cache;  // has_call_site_default
// issues/189: per function, its unpack wrappers by call shape and arity.
static Map<Fun *, Map<cchar *, Fun *> *> unpack_cache;
static Map<PNode *, cchar *> unpacking_refusals;
cchar *unpacking_refusal_at(PNode *send_pnode) { return send_pnode ? unpacking_refusals.get(send_pnode) : nullptr; }
static void refuse_unpacking(AVar *send, cchar *fmt, ...) {
  if (!send || !send->var || !send->var->def) return;
  char buf[512];
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(buf, sizeof(buf), fmt, ap);
  va_end(ap);
  unpacking_refusals.put(send->var->def, if1_cannonicalize_string(if1, buf));
}
static cchar *fun_display_name(Fun *f) { return f && f->sym && f->sym->name ? f->sym->name : "function"; }
// issues/189: the 1-based top-level position of the call's `*t` actual
// while it is being matched (0: none). Matching does not nest, and the
// free functions below (coercion_uses, ...) see no Matcher, so it is
// file state, set and cleared by pattern_match_full_.
static int match_star_at = 0;

// issues/189: the 1-based position of the call's `*t` actual, or 0. The
// frontend marks both a `*t` and a `**d` actual Sym::is_rest; the tuple is
// the unnamed one whose members are tuples.
static int star_actual_at(Vec<AVar *> &args, Vec<cchar *> &names) {
  for (int i = 0; i < args.n; i++) {
    AVar *a = args[i];
    if (!a || !a->var || !a->var->sym || !a->var->sym->is_rest) continue;
    if (i < names.n && names[i]) continue;
    if (!a->out) continue;
    for (CreationSet *cs : a->out->sorted)
      if (cs && sym_tuple->specializers.set_in(cs->sym->type)) return i + 1;
  }
  return 0;
}

// issues/189: is this actual position the call's `*t` tuple, or inside it?
// Any candidate admits it: the tuple's elements are bound to the
// candidate's formals by an unpack wrapper (Matcher::build), which
// re-dispatches with them, so its type is checked there, element by
// element, and not against the formal at its position here.
static bool is_star_actual(MPosition *acpp) {
  return match_star_at && acpp && acpp->pos.n && is_intPosition(acpp->pos[0]) &&
         (int)Position2int(acpp->pos[0]) == match_star_at;
}

static void prefilter_memo_clear();
// Reset pattern.cc module-level state. Called by ifa_reset().
void pattern_reset() {
  cannonical_mposition.clear();
  varargs_funs.clear();
  sym_match_cache.clear();
  prefilter_memo_clear();
  signature_cache.clear();
  call_site_default_cache.clear();
  unpack_cache.clear();
  unpacking_refusals.clear();
  vk_clear();
  pattern_match_hits = 0;
  pattern_match_complete = 0;
  pattern_matches = 0;
}

Match *PMatch::cache_copy() {
  Match *m = new Match(fun);
  form_Map(MapElemMPositionVecCS, x, formal_sets) m->formal_filters.put(x->key, make_AType(*x->value));
  m->visibility_points.copy(visibility_points);
  m->is_partial = is_partial;
  return m;
}

void Match::merge(Match *m) {
  // Merge Matches
  assert(fun == m->fun);
  for (MPosition *p : fun->positional_arg_positions) {
    AType *t1 = formal_filters.get(p), *t2 = m->formal_filters.get(p);
    if (t1 && t2)
      formal_filters.put(p, type_union(t1, t2));
    else if (!t1 && t2)
      formal_filters.put(p, t2);
  }
  visibility_points.set_union(m->visibility_points);
}

static Sym *dispatch_type(Sym *a) {
  if (is_Sym_OUT(a)) return sym_unknown_type;
  if (a->is_symbol) return a;
  if (a->type && a->type->is_symbol) return a->type;
  if (a->must_specialize && a->must_specialize->type_kind != Type_VARIABLE) return a->must_specialize;
  return sym_any;
}

void MPosition::copy(MPosition &p) {
  pos.copy(p.pos);
  up = p.up;
  next = p.next;
  if (p.cp == CANNONICAL_MPOSITION)
    cp = &p;
  else
    cp = p.cp;
}

MPosition::MPosition(MPosition &p) { copy(p); }

MPosition *cannonicalize_mposition(MPosition &p) {
  if (p.cp) return p.cp;
  MPosition *cp = cannonical_mposition.get(&p);
  if (cp) {
    p.cp = cp;
    return cp;
  }
  cp = new MPosition;
  cp->pos.copy(p.pos);
  cannonical_mposition.put(cp);
  cp->cp = CANNONICAL_MPOSITION;
  if (cp->pos.n > 1) {
    MPosition pp(*cp);
    pp.pop();
    cp->up = cannonicalize_mposition(pp);
  }
  return cp;
}

static MPosition *to_formal(MPosition *acp, PMatch *m) {
  MPosition *fcp = m->actual_to_formal_position.get(acp);
  MPosition *result = fcp ? fcp : acp;
  return result;
}

static MPosition *to_actual(MPosition *fcp, PMatch *m) {
  MPosition *acp = m->formal_to_actual_position.get(fcp);
  MPosition *result = acp ? acp : fcp;
  return result;
}

static MPosition *cannonicalize_to_formal(MPosition &ap, PMatch *m) {
  return to_formal(cannonical_mposition.get(&ap), m);
}

// Given type, cp, partial_matches, return funs, using done
void Matcher::pattern_match_sym_internal(Sym *type, MPosition *fcp, Vec<Fun *> &funs, Vec<Sym *> &done) {
  if (!done.set_add(type)) return;
  if (type->match_type) {
    Vec<Fun *> *fs = type->match_type->funs.get(fcp);
    if (fs) funs.set_union(*fs);
  }
  for (Sym *tt : type->dispatch_types) pattern_match_sym_internal(tt, fcp, funs, done);
}

void Matcher::pattern_match_arg(Sym *type, MPosition *cp, Vec<Fun *> &test, Vec<Fun *> &result, int facp) {
  Vec<PMatch *> matches;
  Vec<MPosition *> positions;
  for (Fun *f : test) if (f) {
    // Each candidate maps the actual's own position: assigning the result to
    // `cp` tested every later candidate at an earlier one's formal, so which
    // candidates survived a keyword call depended on the set's order.
    Sym *a = f->arg_syms.get(facp ? to_formal(cp, match_map.get(f)) : cp);
    if (!a) {
      if (f->is_varargs) result.set_add(f);
      continue;
    }
    Sym *m_type = dispatch_type(a);
    if (m_type->specializers.set_in(type)) result.set_add(f);
  }
}

// Given type, cp, partial_matches, return funs, using done
int Matcher::pattern_match_sym(Sym *type, MPosition *acp, Vec<Fun *> *local_matches, Vec<Fun *> &funs,
                               int out_of_position) {
  if (out_of_position) {
    pattern_match_arg(type, acp, *local_matches, funs, 1);
    return funs.n;
  }
  pattern_match_arg(type, acp, function_values, funs, 0);
  Vec<Fun *> *vfn = visible_at(type, acp);
  if (local_matches) {
    if (local_matches->n > vfn->n) {
      for (Fun *f : *vfn) if (f) if (local_matches->set_in(f)) funs.set_add(f);
    } else {
      for (Fun *f : *local_matches) if (f) if (vfn->set_in(f)) funs.set_add(f);
    }
  } else
    funs.set_union(*vfn);
  return funs.n;
}

// The functions whose formal at `acp` is `type` or one of its dispatch types.
Vec<Fun *> *Matcher::visible_at(Sym *type, MPosition *acp) {
  Map<MPosition *, Vec<Fun *> *> *pfm = sym_match_cache.get(type);
  Vec<Fun *> *vfn = 0;
  if (pfm) {
    vfn = pfm->get(acp);
    if (vfn) return vfn;
  }
  Vec<Sym *> done;
  vfn = new Vec<Fun *>;
  pattern_match_sym_internal(type, acp, *vfn, done);
  // ifa/208: a type created during flow analysis can be asked about before
  // build_type_hierarchy has given it its dispatch types. That answer holds
  // only the type's own functions, and caching it froze it: what a later
  // dispatch saw then depended on whether an earlier one had asked. timsort's
  // generated C differed by two temporaries on it. Not cached until built.
  if (!type->dispatch_types_built) return vfn;
  if (!pfm) sym_match_cache.put(type, (pfm = new Map<MPosition *, Vec<Fun *> *>));
  pfm->put(acp, vfn);
  return vfn;
}

Matcher::Matcher(AVar *asend, AVar *aarg0, int ais_closure, Partial_kind apartial) {
  send = asend;
  arg0 = aarg0;
  is_closure = ais_closure;
  is_error = 0;
  partial = apartial;
  ast = asend->var->def->code->ast;
}

Matcher::~Matcher() {
  form_Map(PMatchElem, x, match_map) if (x->value) pmatch_pool.add(x->value);
}

// ifa/185: does `formal`'s arity constraint admit `cs`? A constraint N >= 0
// admits only a CreationSet whose static arity is N. DISPATCH_ARITY_DYNAMIC
// admits only one with no static arity: lost (no_static_arity, list
// layout) or never recorded.
int dispatch_arity_epoch = 0;

static bool arity_admits(Sym *formal, CreationSet *cs) {
  if (!formal || formal->dispatch_arity == -1) return true;
  bool dynamic = cs->no_static_arity || cs->static_arity < 0;
  if (formal->dispatch_arity == DISPATCH_ARITY_DYNAMIC) return dynamic;
  return !dynamic && cs->static_arity == formal->dispatch_arity;
}

void Matcher::update_match_map(AVar *a, CreationSet *cs, MPosition *acp, MPosition *acpp, Vec<Fun *> &new_matches) {
  for (Fun *f : new_matches) if (f) {
    PMatch *m = match_map.get(f);
    if (!m) {
      m = new_PMatch(f);
      match_map.put(f, m);
    }
    // ifa/185: the arity constraint is applied to the POSITIONAL filter,
    // which is the one find_best_cs_match, prune_uncoverable and both
    // dispatch-equivalence collapsers read -- so a CS of the wrong arity
    // is simply not handled by this candidate, exactly as a CS of the
    // wrong class is not. A named actual reaches here twice; on its first
    // (named) visit the positional map is not built yet, so it is checked
    // on the second, when to_formal is correct.
    Sym *formal = acp == acpp ? f->arg_syms.get(to_formal(acpp, m)) : nullptr;
    if (formal && formal->dispatch_arity != -1) uses_dispatch_arity = true;
    if (formal && !arity_admits(formal, cs)) {
      m->actuals.put(acpp, a);
      continue;
    }
    VecCreationSet *t = m->actual_filters.get(acp);
    if (!t) {
      t = new VecCreationSet;
      m->actual_filters.put(acp, t);
      if (acp != acpp) m->actual_named_to_positional.put(acp, acpp);
    }
    t->set_add(cs);
    m->actuals.put(acpp, a);
  }
}

int positional_to_named(PNode *pn, CreationSet *cs, Vec<cchar *> &names, MPosition &pp, MPosition *np) {
  int i = Position2int(pp.last()) - 1;
  if (i < names.n && names[i]) {
    np->copy(pp);
    np->set_top(names[i]);
    return 1;
  }
  return 0;
}

// This is an approximation.  It should really take into account
// the specific CreationSet which contributed at each MPosition
static void add_all_args(MapMPositionAType &m, MPosition *cp, AType *t) {
  if (cp->pos.n != 1) dispatch_read_nested = true;
  AType *tt = m.get(cp);
  if (!tt)
    m.put(cp, t);
  else
    m.put(cp, type_union(tt, t));
}

// ifa/208 item 2: do not walk the members. A candidate admits a member only
// if the member's Sym is a specializer of the candidate's formal type, and a
// Sym knows its CreationSets (`creators`). So when the candidates' formal
// types have few specializers, the members any candidate could admit are
// found from the candidates, by probing the argument's type, and the walk
// over the argument is skipped. othello3's member loop dispatches one method
// against a 950-class receiver union 235 640 times, and about ten members
// are admitted each time.
//
// It finds a SUPERSET of what is admitted. A member with at most one
// candidate is then confirmed by one probe of its visible-function set; one
// with several goes to pattern_match_sym as before. The work is bounded by
// INVERT_BUDGET probes per member, after which the members are walked: a
// candidate with an untyped formal has every Sym as a specializer.
// IFA_ARGINVERT=0 turns it off; =2 walks every member as well and compares.
static int arginvert_mode() {
  static int m = -1;
  if (m < 0) { cchar *v = getenv("IFA_ARGINVERT"); m = v ? atoi(v) : 1; }
  return m;
}
static long arginvert_calls = 0, arginvert_used = 0, arginvert_checked = 0, arginvert_mismatch = 0;
static void arginvert_report() {
  fprintf(stderr, "ARGINVERT calls=%ld inverted=%ld members_checked=%ld mismatches=%ld\n", arginvert_calls,
          arginvert_used, arginvert_checked, arginvert_mismatch);
}

void Matcher::find_arg_matches(AVar *a, MPosition &ap, MPosition *acp, MPosition *acpp, Vec<Fun *> **partial_matches,
                               int recurse, int out_of_position) {
  a->arg_of_send.add(send);
  Vec<Fun *> funs;
  add_all_args(all_args, acpp, a->out);
  if (is_star_actual(acpp) && *partial_matches) {
    // issues/189: every candidate admits every member of the `*t` tuple,
    // and nothing recurses into it. No arity constraint either: the
    // tuple is not the formal's value.
    for (CreationSet *cs : a->out->sorted) if (cs) {
      for (Fun *f : **partial_matches) if (f) {
        PMatch *m = match_map.get(f);
        if (!m) match_map.put(f, (m = new_PMatch(f)));
        VecCreationSet *t = m->actual_filters.get(acp);
        if (!t) {
          m->actual_filters.put(acp, (t = new VecCreationSet));
          if (acp != acpp) m->actual_named_to_positional.put(acp, acpp);
        }
        t->set_add(cs);
        m->actuals.put(acpp, a);
      }
    }
    return;
  }
  enum { INVERT_MIN_WIDTH = 16, INVERT_BUDGET = 4 };
  static Fun *const SEVERAL = (Fun *)(uintptr_t)1;
  Vec<CreationSet *> hit_set, hits;
  Map<CreationSet *, Fun *> one;  // a hit member's only candidate, or SEVERAL
  bool inverted = false;
  const int mode = arginvert_mode();
  if (mode && !out_of_position && *partial_matches && !a->var->sym->aspect && a->out->sorted.n >= INVERT_MIN_WIDTH) {
    long budget = (long)INVERT_BUDGET * a->out->sorted.n;
    inverted = true;
    int from_candidates = 1;
    for (Vec<Fun *> *fs : {*partial_matches, &function_values}) {
      for (Fun *f : *fs) if (f && inverted) {
        Sym *fa = f->arg_syms.get(acp);
        if (!fa) {
          // A candidate with no formal here is never admitted; a function
          // value with none is admitted for every member if it is varargs.
          if (!from_candidates && f->is_varargs) inverted = false;
          continue;
        }
        for (Sym *s : dispatch_type(fa)->specializers) if (s && inverted) {
          if ((budget -= 1 + s->creators.n) < 0) { inverted = false; break; }
          auto probe = [&](CreationSet *c) {
            if (!c || !a->out->set_in(c)) return;
            hit_set.set_add(c);
            if (from_candidates) {
              Fun *o = one.get(c);
              one.put(c, o && o != f ? SEVERAL : f);
            }
          };
          for (CreationSet *c : s->creators) probe(c);
          // A Sym's abstract CreationSet (make_abstract_type) is not among its creators.
          if (s->abstract_type && s->abstract_type->sorted.n == 1) probe(s->abstract_type->sorted[0]);
        }
      }
      from_candidates = 0;
    }
    if (mode == 2) {
      static bool registered = false;
      if (!registered) registered = true, atexit(arginvert_report);
    }
    arginvert_calls++;
    if (inverted) {
      arginvert_used++;
      for (CreationSet *c : hit_set) if (c) hits.add(c);
      std::sort(hits.v, hits.v + hits.n, [](CreationSet *x, CreationSet *y) { return x->id < y->id; });
    }
  }
  // What the inversion gives for one member: exactly what pattern_match_sym
  // gives, or nothing for a member that is not a hit.
  auto inverted_match = [&](CreationSet *cs, Vec<Fun *> &out) {
    Fun *o = one.get(cs);
    if (o == SEVERAL) return pattern_match_sym(cs->sym, acp, *partial_matches, out, 0);
    pattern_match_arg(cs->sym, acp, function_values, out, 0);
    if (o && visible_at(cs->sym, acp)->set_in(o)) out.set_add(o);
    return out.n;
  };
  const bool walk = !inverted || mode == 2;
  for (CreationSet *cs : (walk ? a->out->sorted : hits)) {
    Sym *sym = cs->sym;
    if (a->var->sym->aspect) {
      if (!a->var->sym->aspect->specializers.set_in(cs->sym) &&
          (cs->sym != sym_nil_type || !sym_object->specializers.set_in(a->var->sym->aspect)))
        continue;
      sym = a->var->sym->aspect;
    }
    Vec<Fun *> new_funs;
    if (inverted && !walk) {
      if (!inverted_match(cs, new_funs)) continue;
    } else {
      if (inverted) {  // check mode
        Vec<Fun *> fast, general;
        if (hit_set.set_in(cs)) inverted_match(cs, fast);
        pattern_match_sym(sym, acp, *partial_matches, general, 0);
        bool same = fast.set_count() == general.set_count();
        for (Fun *f : general) if (f && !fast.set_in(f)) same = false;
        arginvert_checked++;
        if (!same && ++arginvert_mismatch <= 10)
          fprintf(stderr, "ARGINVERT mismatch: member %s id %d (cs %d): inverted %d, walked %d\n",
                  sym->name ? sym->name : "?", sym->id, cs->id, fast.set_count(), general.set_count());
      }
      if (!pattern_match_sym(sym, acp, *partial_matches, new_funs, out_of_position)) continue;
    }
    update_match_map(a, cs, acp, acpp, new_funs);
    if (recurse && cs->vars.n) {  // for recursive ap == app
      Vec<Fun *> rec_funs, tfuns, *rec_funs_p = &rec_funs;
      tfuns.move(new_funs);
      for (Fun *f : tfuns) if (f) {
        Sym *a = f->arg_syms.get(to_formal(acpp, match_map.get(f)));
        assert(a || f->is_varargs);
        if (a && a->is_pattern)
          rec_funs.set_add(f);
        else
          new_funs.set_add(f);
      }
      if (rec_funs.n) {
        find_all_matches(cs, cs->vars, cs->sym->has_names, &rec_funs_p, ap, out_of_position);
        funs.set_union(rec_funs);
      }
    }
    funs.set_union(new_funs);
  }
  if (!*partial_matches) {
    *partial_matches = new Vec<Fun *>(funs);
  } else {
    Vec<Fun *> saved_matches;
    saved_matches.move(**partial_matches);
    for (Fun *f : saved_matches) if (f) {
      if (funs.set_in(f))
        (*partial_matches)->set_add(f);
      else if (acpp->up && !f->arg_syms.get(to_formal(acpp->up, match_map.get(f)))->is_pattern)
        (*partial_matches)->set_add(f);
    }
    (*partial_matches)->set_union(funs);
  }
}

int compar_last_position(const void *ai, const void *aj) {
  MPosition *i = *(MPosition **)ai;
  MPosition *j = *(MPosition **)aj;
  if (i->pos.n > j->pos.n)
    return 1;
  else if (i->pos.n < j->pos.n)
    return -1;
  int ii = Position2int(i->pos[i->pos.n - 1]);
  int jj = Position2int(j->pos[j->pos.n - 1]);
  return (ii > jj) ? 1 : ((ii < jj) ? -1 : 0);
}

void Matcher::build_positional_map(MPosition &app, int nactuals, Vec<Fun *> **funs) {
  if (*funs) {
    for (Fun *f : **funs) if (f) {
      PMatch *m = match_map.get(f);
      Vec<MPosition *> fcpps_for_fcnps, acpps_for_acnps, unused_acpps, unused_fcpps;
      // map and collect named argument positions (at this level)
      for (int i = 0; i < m->actual_filters.n; i++) {
        MPosition *acp = m->actual_filters[i].key;
        if (acp && !acp->last_is_positional() && acp->prefix_to_last(app)) {
          MPosition *acnp = acp;
          MPosition fnp;
          if (acp->up) fnp.copy(*to_formal(acp->up, m));
          fnp.push(acp->last());
          MPosition *fcnp = cannonicalize_mposition(fnp);
          MPosition *acpp = m->actual_named_to_positional.get(acnp);
          MPosition *fcpp = f->named_to_positional.get(fcnp);
          // A keyword no formal has, in a call of a `**kw` function: it
          // takes a place among the positionals, and the signature wrapper
          // binds it.
          if (!fcpp && f->kw_pos) continue;
          acpps_for_acnps.set_add(acpp);
          fcpps_for_fcnps.set_add(fcpp);
          m->actual_to_formal_position.put(acpp, fcpp);
          m->formal_to_actual_position.put(fcpp, acpp);
          if (acpp != fcpp) mapped_positions.put(acpp, 1);
        }
      }
      app.push(1);
      // collect actual positions not used by named arguments (at this level)
      for (int i = 0; i < nactuals; i++) {
        MPosition *acpp = cannonicalize_mposition(app);
        if (!acpps_for_acnps.set_in(acpp)) unused_acpps.add(acpp);
        app.inc();
      }
      app.pop();
      // sort unused positions
      qsort(unused_acpps.v, unused_acpps.n, sizeof(void *), compar_last_position);
      // build a maps for actual positionals <-> formal positionals
      MPosition fpp(*cannonicalize_to_formal(app, m));
      fpp.push(1);
      for (int i = 0; i < unused_acpps.n; i++) {
        MPosition *fcpp = cannonicalize_mposition(fpp);
        while (fcpps_for_fcnps.set_in(fcpp)) {
          fpp.inc();
          fcpp = cannonicalize_mposition(fpp);
        }
        m->actual_to_formal_position.put(unused_acpps[i], fcpp);
        m->formal_to_actual_position.put(fcpp, unused_acpps[i]);
        if (unused_acpps[i] != fcpp) mapped_positions.put(unused_acpps[i], 1);
        fpp.inc();
      }
    }
  }
}

// ifa/207: before the first position builds a PMatch for every candidate it
// admits, drop the candidates some later position admits for none of its
// members. At the top level each position leaves exactly the candidates it
// admits (find_arg_matches), so the result is the intersection either way;
// this only skips the PMatches the later positions would have thrown away.
// It pays where the first position is a selector naming many functions and
// the rest are narrow: a member read on a wide receiver, matched again for
// each new member (incremental matching's delta runs), built 251 PMatches
// for ~7 survivors on a deepcopy bench. The test per position is the
// walk's own (visible_at, what pattern_match_sym reads), so only the simple
// case is taken: no aspect, no `*` actual, and at most 16 members after the
// first position. A function value is never dropped: pattern_match_sym adds
// the function values a position admits whatever the candidate list, so one
// can re-enter after an earlier position dropped it, and dropping it sooner
// would change the PMatch it re-enters with. An ordinary candidate a position
// rejects cannot re-enter. IFA_PREFILTER=0 turns it off; =2
// matches again without it and compares.
static int prefilter_mode() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_PREFILTER") ? atoi(getenv("IFA_PREFILTER")) : 1;
  return e;
}
static int prefilter_force = -1;  // the check mode's second run sets 0
// The candidate list a position starts from is find_visible_functions's,
// a function of the selector's type and the visibility point alone; so its
// intersection with what one member admits at one position is memoised on
// those four. Cleared with sym_match_cache when the dispatch tables change.
class PrefilterMemo : public gc {
 public:
  AType *sel;
  PNode *vp;
  MPosition *acp;
  Sym *member;
  Vec<Fun *> funs;
};
static Map<void *, Vec<PrefilterMemo *> *> prefilter_memo;
static void prefilter_memo_clear() {
  prefilter_memo.clear();
  for (auto &x : prefilter_memo.e) x = {};
}
static long prefilter_used = 0, prefilter_why[5];
Vec<Fun *> *Matcher::prefilter_admitted(AType *sel, PNode *vp, MPosition *acp, Sym *member, Vec<Fun *> *init) {
  uint64_t h = mc_mix(mc_mix(mc_mix(mc_mix(1469598103934665603ULL, (uintptr_t)sel), (uintptr_t)vp), (uintptr_t)acp),
                      (uintptr_t)member);
  void *k = mc_key(h);
  Vec<PrefilterMemo *> *b = prefilter_memo.get(k);
  if (!b) prefilter_memo.put(k, (b = new Vec<PrefilterMemo *>));
  for (PrefilterMemo *m : *b)
    if (m->sel == sel && m->vp == vp && m->acp == acp && m->member == member) return &m->funs;
  PrefilterMemo *m = new PrefilterMemo;
  m->sel = sel, m->vp = vp, m->acp = acp, m->member = member;
  Vec<Fun *> *v = visible_at(member, acp);
  Vec<Fun *> *small = init->n < v->n ? init : v, *large = small == init ? v : init;
  for (Fun *f : *small) if (f && large->set_in(f)) m->funs.set_add(f);
  // visible_at's answer for a type without its dispatch types yet is not
  // final (ifa/208), so neither is this.
  if (member->dispatch_types_built) b->add(m);
  return &m->funs;
}

void Matcher::prefilter_candidates(Vec<AVar *> &args, Vec<Fun *> **partial_matches) {
  int mode = prefilter_force >= 0 ? prefilter_force : prefilter_mode();
  if (!mode) return;
  if (args.n < 2) return (void)++prefilter_why[0];
  if (match_star_at) return (void)++prefilter_why[2];
  int width = 0;
  for (int i = 1; i < args.n; i++) {
    if (!args[i] || args[i]->var->sym->aspect) return (void)++prefilter_why[3];
    width += args[i]->out->sorted.n;
  }
  if (width > 16) return (void)++prefilter_why[4];
  // One group per position: each member's admitted set, visible_at's cached one
  // as it is (cut to the candidate list `init` when there is one). A candidate
  // stays if every group has a set holding it, so walk the group with the fewest
  // and probe the rest. No set as large as a position's is ever built: with no
  // candidate list (every function visible) and a later position that admits
  // thousands, copying it was a large allocation per dispatch, and shedskin's
  // analysis spent most of a pass collecting garbage for it (pyc issues/226).
  // With no list the first position takes part too; it is usually the narrowest.
  Vec<Fun *> *init = *partial_matches;
  Vec<Fun *> cur;
  Vec<Vec<Fun *> *> sets;
  Vec<int> ends;  // of each group, in `sets`
  int base = -1;
  long base_n = 0;
  MPosition p;
  p.push(1);
  for (int i = 0; i < args.n; i++, p.inc()) {
    if (!i && (init || !args[0] || args[0]->var->sym->aspect || args[0]->out->sorted.n > 16)) continue;
    MPosition *acp = cannonicalize_mposition(p);
    if (!acp) {
      if (!i) continue;
      return;
    }
    long size = 0;
    for (CreationSet *c : args[i]->out->sorted) if (c) {
      Vec<Fun *> *v = init ? prefilter_admitted(args[0]->out, visibility_point_, acp, c->sym, init) : visible_at(c->sym, acp);
      sets.add(v);
      size += v->n;
    }
    if (base < 0 || size < base_n) base = ends.n, base_n = size;
    ends.add(sets.n);
  }
  for (int k = base ? ends[base - 1] : 0; k < ends[base]; k++)
    for (Fun *f : *sets[k]) if (f) {
      bool in_all = true;
      for (int g = 0, at = 0; g < ends.n && in_all; at = ends[g++]) {
        if (g == base) continue;
        bool in = false;
        for (int q = at; q < ends[g] && !in; q++) in = sets[q]->set_in(f) != nullptr;
        in_all = in;
      }
      if (in_all) cur.set_add(f);
    }
  // The function values on the list stay (see above).
  if (init)
    for (Fun *f : function_values) if (f && init->set_in(f)) cur.set_add(f);
  ++prefilter_used;
  if (init)
    init->move(cur);
  else
    *partial_matches = new Vec<Fun *>(cur);
}

void Matcher::find_all_matches(CreationSet *cs, Vec<AVar *> &args, Vec<cchar *> &names, Vec<Fun *> **partial_matches,
                               MPosition &app, int out_of_position) {
  // determine named arguments
  int some_named = 0;
  app.push(1);
  for (AVar *av : args) {
    MPosition anp;
    if (getenv("PYC_DBG_BADKW")) {
      int i = Position2int(app.last()) - 1;
      if (i >= 0 && i < names.n && names[i])
        fprintf(stderr, "[kwseen] named actual '%s' at pos %d (cs=%s)\n", names[i], i + 1,
                cs && cs->sym && cs->sym->name ? cs->sym->name : "?");
    }
    if (positional_to_named(send->var->def, cs, names, app, &anp)) {
      MPosition *acpp = cannonicalize_mposition(app);
      if (acpp) {
        MPosition *acnp = cannonicalize_mposition(anp);
        find_arg_matches(av, anp, acnp, acpp, partial_matches, 0, out_of_position);
        some_named = 1;
      }
    }
    app.inc();
  }
  // build positional map
  app.pop();
  if (some_named) build_positional_map(app, args.n, partial_matches);
  if (!cs && !some_named && !out_of_position) prefilter_candidates(args, partial_matches);
  // match all arguments
  app.push(1);
  for (AVar *av : args) {
    MPosition *acpp = cannonicalize_mposition(app);
    if (acpp) {
      int local_out_of_position = out_of_position;
      if (!local_out_of_position) {
        if (mapped_positions.get(acpp)) local_out_of_position = 1;
      }
      find_arg_matches(av, app, acpp, acpp, partial_matches, 1, local_out_of_position);
    }
    app.inc();
  }
  app.pop();
}

static int subsumes_arg(PMatch *x, PMatch *y, MPosition *acpp, CreationSet *cs, int *identical) {
  // issues/189: the `*t` tuple is not any candidate's formal value, so it
  // says nothing about which is more specific (and has no dispatch type).
  if (is_star_actual(acpp)) return 0;
  MPosition *xp = to_formal(acpp, x), *yp = to_formal(acpp, y);
  // A surplus actual of a varargs candidate has no formal, so it gives no
  // preference: two overrides that both take `*args` are told apart by the
  // formals they do have (the receiver).
  Sym *xformal = x->fun->arg_syms.get(xp), *yformal = y->fun->arg_syms.get(yp);
  if (!xformal || !yformal) {
    if (xformal || yformal) *identical = 0;
    return 0;
  }
  Sym *xtype = dispatch_type(xformal);
  Sym *ytype = dispatch_type(yformal);
  Sym *atype = cs->sym;
  if (xtype != ytype) *identical = 0;

  // promotion
  int pri = 1 << 10;
  if (!x->promotion_substitutions.get(xp) && y->promotion_substitutions.get(yp)) return -pri;
  if (x->promotion_substitutions.get(xp) && !y->promotion_substitutions.get(yp)) return pri;
  xtype = x->formal_dispatch_types.get(xp);
  ytype = y->formal_dispatch_types.get(yp);
  xtype = xtype->type;  // ignore constants
  ytype = ytype->type;  // ignore constants
  // sum by value
  pri = pri / 2;
  if (xtype != ytype) {
    if (xtype->isa.set_in(atype)) {
      if (!ytype->isa.set_in(atype)) return -pri;
    } else if (ytype->isa.set_in(atype))
      return pri;
  }
  atype = atype->type;
  // sum by type
  pri = pri / 2;
  if (xtype != ytype) {
    if (xtype->isa.set_in(atype)) {
      if (!ytype->isa.set_in(atype)) return -pri;
    } else if (ytype->isa.set_in(atype))
      return pri;
  }
  // type hierarchy
  pri = pri / 2;
  if (xtype != ytype) {
    if (xtype->specializers.set_in(ytype)) {
      if (!ytype->specializers.set_in(xtype)) return pri;
    } else if (ytype->specializers.set_in(xtype))
      return -pri;
    // ifa/130 A1: neither specializes the other -- two bases of the
    // argument's class, `class B(C, D)` reaching both `C.f` and `D.f`. That
    // is what the class's C3 linearization (`dispatch_types`, the method
    // resolution order) orders: the one earlier in the ARGUMENT's MRO is
    // the more specific, as Python resolves `B().f` to `C.f`. It was
    // reported as an ambiguous call.
    else {
      Sym *k = cs->sym;
      int xi = k ? k->dispatch_types.index(xtype) : -1, yi = k ? k->dispatch_types.index(ytype) : -1;
      if (xi >= 0 && yi >= 0 && xi != yi) return xi < yi ? -pri : pri;
    }
  }
  // ifa/185: arity. A formal constrained to the CS's arity is more
  // specific than one that is not, as a subclass is than its base: both
  // admit the CS (arity_admits), and the constrained one must win.
  pri = pri / 2;
  {
    Sym *xf = x->fun->arg_syms.get(xp), *yf = y->fun->arg_syms.get(yp);
    int xa = xf ? xf->dispatch_arity : -1, ya = yf ? yf->dispatch_arity : -1;
    if (xa != ya) {
      *identical = 0;
      if (xa != -1 && ya == -1) return -pri;
      if (xa == -1 && ya != -1) return pri;
    }
  }
  // coercion
  pri = pri / 2;
  if (xtype != ytype) {
    int xx = !!x->coercion_substitutions.get(xp), yy = !!y->coercion_substitutions.get(yp);
    if (!xx && yy) return -pri;
    if (xx && !yy) return pri;
    if (xx && yy) {
      Sym *t = coerce_num(xtype, ytype);
      if (t == ytype) return -pri;
      if (t == xtype) return pri;
    }
  }
  // instantiation
  pri = pri / 2;
  xtype = x->generic_substitutions.get(x->fun->arg_syms.get(xp)->must_specialize);
  ytype = y->generic_substitutions.get(y->fun->arg_syms.get(yp)->must_specialize);
  xtype = xtype ? xtype->type : 0;  // ignore parameters
  ytype = ytype ? ytype->type : 0;  // ignore parameters
  if (xtype && !ytype) return pri;
  if (!xtype && ytype) return -pri;
  // parameter
  pri = pri / 2;
  xtype = x->generic_substitutions.get(x->fun->arg_syms.get(xp)->must_specialize);
  ytype = y->generic_substitutions.get(y->fun->arg_syms.get(yp)->must_specialize);
  if ((xtype && xtype->is_constant) && (!ytype || !ytype->is_constant)) return -pri;
  if ((!xtype || !xtype->is_constant) && (ytype && ytype->is_constant)) return pri;
  // constant
  pri = pri / 2;
  xtype = x->formal_dispatch_types.get(xp);
  ytype = y->formal_dispatch_types.get(yp);
  if (xtype != ytype) {
    if (xtype->specializers.set_in(ytype)) {
      if (!ytype->specializers.set_in(xtype)) return pri;
    } else if (ytype->specializers.set_in(xtype))
      return -pri;
  }
  return 0;
}

#define ABS(_x) (((_x) < 0) ? -(_x) : (_x))
int Matcher::subsumes(PMatch *x, PMatch *y, MPosition &app, Vec<CreationSet *> &csargs) {
  int result = 0, identical = 1;
  app.push(1);
  for (int i = 0; i < csargs.n; i++) {
    MPosition *acpp = cannonicalize_mposition(app);
    int r = subsumes_arg(x, y, acpp, csargs[i], &identical);
    if (ABS(r) > ABS(result))
      result = r;
    else if (ABS(r) < ABS(result)) {
    } else if (r && r != result) {
      result = 0;  // ambiguous
      goto Lreturn;
    }
    app.inc();
  }
  if (identical && !result) {
    if (x->fun->sym->nesting_depth > y->fun->sym->nesting_depth) result = -1;
    if (x->fun->sym->nesting_depth < y->fun->sym->nesting_depth) result = 1;
  }
Lreturn:
  app.pop();
  log(LOG_DISPATCH, "%d- %d subsumes? %d: %d\n", send->var->sym->id, x->fun->sym->id, y->fun->sym->id, result);
  result = result < 0 ? -1 : ((result > 0) ? 1 : 0);
  return result;
}

void Matcher::set_filters(Vec<CreationSet *> &csargs, MPosition &app, Vec<Fun *> &matches,
                          Vec<Vec<CreationSet *> *> &cls) {
  for (Fun *f : matches) {
    PMatch *m = match_map.get(f);
    app.push(1);
    for (int i = 0; i < csargs.n; i++) {
      MPosition *fcpp = cannonicalize_to_formal(app, m);
      VecCreationSet *t = m->formal_sets.get(fcpp);
      if (!t) {
        t = new VecCreationSet;
        m->formal_sets.put(fcpp, t);
      }
      // Issue 037: csargs[i] may be the representative of a
      // dispatch-equivalence class (find_best_matches collapses
      // CSs the candidate cannot distinguish); the filter must
      // admit every member, exactly as full enumeration would.
      if (i < cls.n && cls[i])
        for (CreationSet *ccs : *cls[i]) t->set_add(ccs);
      else
        t->set_add(csargs[i]);
      app.inc();
    }
    app.pop();
  }
}

PMatch *Matcher::build_PMatch(Fun *f, PMatch *m) {
  PMatch *mm = match_map.get(f);
  if (!mm) {
    mm = new_PMatch(f);
    match_map.put(f, mm);
  }
  assert(m != mm);
  // NOTE: ensure handling is correct destructuring
  mm->actuals.copy(m->actuals);
  mm->formal_dispatch_types.copy(m->formal_dispatch_types);
  mm->actual_filters.clear();  // not needed
  form_Map(MapElemMPositionVecCS, x, m->formal_sets) {
    if (VecCreationSet *t = mm->formal_sets.get(x->key))
      t->set_union(*x->value);
    else
      mm->formal_sets.put(x->key, x->value);
  }
  mm->actual_named_to_positional.clear();  // not needed
  mm->actual_to_formal_position.copy(m->actual_to_formal_position);
  mm->formal_to_actual_position.copy(m->formal_to_actual_position);
  mm->order_substitutions.copy(m->order_substitutions);
  mm->default_args.copy(m->default_args);
  mm->generic_substitutions.copy(m->generic_substitutions);
  mm->coercion_substitutions.copy(m->coercion_substitutions);
  mm->promotion_substitutions.copy(m->promotion_substitutions);
  mm->is_partial = m->is_partial;
  return mm;
}

template <class C>
class MapCacheHashFns : public gc {
 public:
  static unsigned int hash(C a) {
    unsigned int h = 0, x = 0;
    for (int i = 0; i < a->n; i++)
      if (a->v[i].key) {
        h += open_hash_primes[x++ % 256] * (uintptr_t)a->v[i].key;
        h += open_hash_primes[x++ % 256] * (uintptr_t)a->v[i].value;
      }
    return h;
  }
  static int equal(C a, C b) {
    for (int i = 0; i < a->n; i++)
      if (a->v[i].key && b->get(a->v[i].key) != a->v[i].value) return 0;
    for (int i = 0; i < b->n; i++)
      if (b->v[i].key && a->get(b->v[i].key) != b->v[i].value) return 0;
    return 1;
  }
};
typedef Map<MPosition *, Sym *> CoercionMap;
typedef CoercionMap PromotionMap;
typedef Map<Sym *, Sym *> GenericMap;
typedef Map<MPosition *, MPosition *> OrderMap;
class CoercionCache : public gc {
 public:
  HashMap<CoercionMap *, MapCacheHashFns<CoercionMap *>, Fun *> cache;
};
class PromotionCache : public CoercionCache {};
class GenericCache : public gc {
 public:
  HashMap<GenericMap *, MapCacheHashFns<GenericMap *>, Fun *> cache;
};
class OrderCache : public gc {
 public:
  HashMap<OrderMap *, MapCacheHashFns<OrderMap *>, Fun *> cache;
};

class DefaultCacheHashFns {
 public:
  static unsigned int hash(Vec<MPosition *> *a) {
    unsigned int h = 0, x = 0;
    for (MPosition *p : *a) h += open_hash_primes[x++ % 256] * (uintptr_t)p;
    return h;
  }
  static int equal(Vec<MPosition *> *a, Vec<MPosition *> *b) {
    if (a->n != b->n) return 0;
    for (int i = 0; i < a->n; i++)
      if (a->v[i] != b->v[i]) return 0;
    return 1;
  }
};
class DefaultCache : public gc {
 public:
  HashMap<Vec<MPosition *> *, DefaultCacheHashFns, Fun *> cache;
};

static void fixup_maps(PMatch *m, Map<MPosition *, MPosition *> &formal_to_formal) {
  Map<MPosition *, MPosition *> a2f, f2a;
  a2f.move(m->actual_to_formal_position);
  f2a.move(m->formal_to_actual_position);
  form_MPositionMPosition(x, a2f) {
    if (MPosition *y = formal_to_formal.get(x->value)) m->actual_to_formal_position.put(x->key, y);
  }
  form_MPositionMPosition(x, f2a) {
    if (MPosition *y = formal_to_formal.get(x->key)) m->formal_to_actual_position.put(y, x->value);
  }
  Map<MPosition *, VecCreationSet *> formal_sets;
  formal_sets.move(m->formal_sets);
  form_Map(MapElemMPositionVecCS, x, formal_sets) {
    if (MPosition *y = formal_to_formal.get(x->key)) m->formal_sets.put(y, x->value);
  }
}

static void fixup_maps_for_defaults(PMatch *m, Fun *oldf, Vec<MPosition *> &defaults) {
  Vec<MPosition *> defaults_set;
  defaults_set.set_union(defaults);
  Map<MPosition *, MPosition *> formal_to_formal;
  for (MPosition *p : oldf->positional_arg_positions) {
    // if that formal position (or any above) nolonger exists, skip it
    MPosition tmp(*p), newp;
    for (int i = p->pos.n; i <= 0; i--) {
      tmp.pos.n = i;
      tmp.cp = 0;  // not cannonical
      if (defaults_set.set_in(cannonicalize_mposition(tmp))) goto Lskip;
    }
    // at each level, count those before which nolonger exist and
    // subtract from newp
    for (int i = 0; i < p->pos.n; i++) {
      int offset = 0;
      tmp.copy(*p);
      tmp.pos.n = i + 1;
      for (int j = 0; j < Position2int(p->pos[i]); j++) {
        tmp.pos[i] = int2Position(j + 1);
        tmp.cp = 0;  // not cannonical
        if (defaults_set.set_in(cannonicalize_mposition(tmp))) offset++;
      }
      newp.push(int2Position(Position2int(p->pos[i]) - offset));
    }
    formal_to_formal.put(p, cannonicalize_mposition(newp));
  Lskip:;
  }
  fixup_maps(m, formal_to_formal);
}

static bool is_rest_actual(AVar *a) { return a && a->var && a->var->sym && a->var->sym->is_rest; }

// issues/189: the arity every member of a `*t` tuple agrees on, or -1 when
// one is not a tuple of an arity known here (a list's `*` makes a tuple of
// run-time length) or two disagree.
static int star_tuple_arity(AVar *t) {
  int arity = -1;
  if (!t || !t->out || !t->out->sorted.n) return -1;
  for (CreationSet *cs : t->out->sorted) if (cs) {
    if (!sym_tuple->specializers.set_in(cs->sym->type) || cs->no_static_arity || cs->static_arity < 0) return -1;
    if (arity >= 0 && arity != cs->static_arity) return -1;
    arity = cs->static_arity;
  }
  return arity;
}

// The call's top-level actuals bind the wrapper's formals one for one.
static void identity_positions(PMatch *m) {
  m->actual_to_formal_position.clear();
  m->formal_to_actual_position.clear();
  form_MPositionAVar(x, m->actuals) {
    MPosition *p = x->key;
    if (!p || p->pos.n != 1 || !p->last_is_positional()) continue;
    m->actual_to_formal_position.put(p, p);
    m->formal_to_actual_position.put(p, p);
  }
  m->default_args.clear();
}

Fun *Matcher::build(PMatch *m, Vec<Fun *> &done_matches) {
  Fun *f = m->fun, *fnew;
  if (m->generic_substitutions.n) {
    GenericCache *c = f->generic_cache;
    if (!c) c = f->generic_cache = new GenericCache;
    if (!(fnew = c->cache.get(&m->generic_substitutions))) {
      f = if1->callback->instantiate_generic(f, m->generic_substitutions);
      if (f) c->cache.put(new GenericMap(m->generic_substitutions), f);
    } else
      f = fnew;
    if (!f || done_matches.set_in(f)) return 0;
    done_matches.set_add(f);
    m->generic_substitutions.clear();
    m = build_PMatch(f, m);
  }
  // issues/189: `f(..., *t, ...)`. Route the call through a wrapper that
  // takes the actuals as they are, indexes the tuple, and calls again with
  // its elements in its place; that call binds them as positionals,
  // defaults, `*args` and all, by the ordinary rules. The tuple's arity
  // decides the wrapper, so it must be one arity, known here.
  //
  // Except a call already in f's own shape: one actual per formal, the
  // tuple at `*args` and, if f has `**kw`, a marked dict there. That is
  // `inner(x, *args, **kw)` forwarding, and it is what a signature
  // wrapper's own call looks like, so it must not be wrapped again.
  auto star_direct = [&]() {
    if (!f->is_varargs || f->rest_pos != match_star_at) return false;
    int nactuals = 0;
    AVar *at_kw = nullptr;
    form_MPositionAVar(x, m->actuals) {
      MPosition *p = x->key;
      if (!p || p->pos.n != 1 || !p->last_is_positional()) continue;
      int i = (int)Position2int(p->pos[0]);
      if (i > nactuals) nactuals = i;
      if (i == f->kw_pos) at_kw = x->value;
    }
    if (top_names)
      for (int i = 0; i < top_names->n; i++)
        if (top_names->v[i]) return false;
    return nactuals == f->sym->has.n && (!f->kw_pos || is_rest_actual(at_kw));
  };
  if (match_star_at && !star_direct()) {
    MPosition sp;
    sp.push(match_star_at);
    AVar *star = m->actuals.get(cannonicalize_mposition(sp));
    int arity = star_tuple_arity(star);
    if (arity < 0) {
      // Not while the tuple is still untyped: that is a pass, not a verdict.
      if (star && star->out && star->out->sorted.n)
        refuse_unpacking(send, "'*' unpacking into the named parameters of %s() needs a tuple of one length known "
                         "at compile time; a list, or tuples of different lengths, are not supported (issues/189)",
                         fun_display_name(f));
      return 0;
    }
    int nactuals = 0;
    form_MPositionAVar(x, m->actuals) {
      MPosition *p = x->key;
      if (p && p->pos.n == 1 && p->last_is_positional() && (int)Position2int(p->pos[0]) > nactuals)
        nactuals = (int)Position2int(p->pos[0]);
    }
    // CPython's TypeError for too many, as the refusal. (Too few is the
    // wrapper's own call's, at the callee.) The callee itself is position
    // 1, so the positionals CPython counts are one fewer, self included.
    if (!f->rest_pos) {
      int star_formal = f->star_pos();
      int nplain = star_formal ? star_formal - 1 : f->sym->has.n;
      int given = match_star_at - 1 + arity;
      if (given > nplain) {
        refuse_unpacking(send, "%s() takes %d positional argument%s but %d %s given", fun_display_name(f), nplain - 1,
                         nplain - 1 == 1 ? "" : "s", given - 1, given - 1 == 1 ? "was" : "were");
        return 0;
      }
    }
    Vec<cchar *> names;
    std::string key = std::to_string(nactuals) + "*" + std::to_string(match_star_at) + "#" + std::to_string(arity);
    for (int i = 0; i < nactuals; i++) {
      cchar *name = top_names && i < top_names->n ? top_names->v[i] : nullptr;
      names.add(name);
      key += "|";
      if (name) key += name;
    }
    IFAAST *site = if1->callback->has_call_site_default(f) ? ast : nullptr;
    if (site) key += "@" + std::to_string((uintptr_t)site);
    cchar *k = if1_cannonicalize_string(if1, key.c_str());
    Map<cchar *, Fun *> *c = unpack_cache.get(f);
    if (!c) unpack_cache.put(f, (c = new Map<cchar *, Fun *>));
    Fun *w = c->get(k);
    if (!w) {
      w = if1->callback->unpack_wrapper(f, match_star_at, arity, names, site);
      if (w) c->put(k, w);
    }
    if (!w || done_matches.set_in(w)) return 0;
    done_matches.set_add(w);
    m = build_PMatch(w, m);
    identity_positions(m);
    f = w;
  } else
  // ROADMAP 6.1, issues/182: a function with `*args` or `**kw`. Route the
  // call through a wrapper for its shape -- how many positionals, which
  // keywords -- unless this IS the wrapper's own call: one positional
  // actual per formal, the rest and keyword-dict ones marked Sym::is_rest.
  if (f->is_varargs) {
    int nactuals = 0, nmarked = 0;
    AVar *at_rest = nullptr, *at_kw = nullptr;
    form_MPositionAVar(x, m->actuals) {
      MPosition *p = x->key;
      if (!p || p->pos.n != 1 || !p->last_is_positional()) continue;
      int i = (int)Position2int(p->pos[0]);
      if (i > nactuals) nactuals = i;
      if (i == f->rest_pos) at_rest = x->value;
      if (i == f->kw_pos) at_kw = x->value;
      if (is_rest_actual(x->value)) nmarked++;
    }
    int npositional = 0;
    Vec<cchar *> keywords;
    std::string key;
    for (int i = 0; i < nactuals; i++) {
      cchar *name = top_names && i < top_names->n ? top_names->v[i] : nullptr;
      if (name) {
        keywords.add(name);
        key += "|";
        key += name;
      } else if (keywords.n)
        return 0;  // a positional after a keyword
      else
        npositional++;
    }
    bool direct = !keywords.n && nactuals == f->sym->has.n && (!f->rest_pos || is_rest_actual(at_rest)) &&
                  (!f->kw_pos || is_rest_actual(at_kw));
    // An already-packed actual (the caller's `*t` or `**d`) is the whole
    // rest tuple or keyword dict: it binds nothing else, in no other call.
    if (direct ? nmarked != (f->rest_pos ? 1 : 0) + (f->kw_pos ? 1 : 0) : nmarked != 0) {
      refuse_unpacking(send, "'**' unpacking into the named parameters of %s() is not supported; it binds only "
                       "a '**kw' parameter (issues/189)", fun_display_name(f));
      return 0;
    }
    if (!direct) {
      key = std::to_string(npositional) + key;
      IFAAST *site = if1->callback->has_call_site_default(f) ? ast : nullptr;
      if (site) key += "@" + std::to_string((uintptr_t)site);
      cchar *k = if1_cannonicalize_string(if1, key.c_str());
      Map<cchar *, Fun *> *c = signature_cache.get(f);
      if (!c) signature_cache.put(f, (c = new Map<cchar *, Fun *>));
      Fun *w = c->get(k);
      if (!w) {
        w = if1->callback->signature_wrapper(f, npositional, keywords, site);
        if (w) c->put(k, w);
      }
      if (!w || done_matches.set_in(w)) return 0;
      done_matches.set_add(w);
      m = build_PMatch(w, m);
      // The wrapper's formals are exactly the actuals, in order.
      identity_positions(m);
      f = w;
    }
  } else {
    form_MPositionAVar(x, m->actuals)
      if (x->key && x->key->pos.n == 1 && is_rest_actual(x->value)) {
        refuse_unpacking(send, "'**' unpacking into the named parameters of %s() is not supported; it binds only "
                         "a '**kw' parameter (issues/189)", fun_display_name(f));
        return 0;
      }
  }
  if (!f->is_varargs && f->kwonly_pos) {
    // issues/182: a keyword-only formal takes no positional actual.
    form_MPositionAVar(x, m->actuals) {
      MPosition *acpp = x->key;
      if (!acpp || acpp->pos.n != 1 || !acpp->last_is_positional()) continue;
      int i = (int)Position2int(acpp->pos[0]) - 1;
      if (top_names && i < top_names->n && top_names->v[i]) continue;
      MPosition *fcpp = to_formal(acpp, m);
      if (fcpp->pos.n == 1 && fcpp->last_is_positional() && (int)Position2int(fcpp->last()) >= f->kwonly_pos)
        return 0;
    }
  }
  if (m->default_args.n) {
    // issues/103: which actual positions ended up mapped to which
    // formals, and which formals are being defaulted. Probe-only.
    if (getenv("PYC_DBG_BADKW")) {
      fprintf(stderr, "[kwmap] fun=%s defaults=%d |", f->sym && f->sym->name ? f->sym->name : "?",
              m->default_args.n);
      for (int i = 0; i < m->actual_to_formal_position.n; i++) {
        MPosition *k = m->actual_to_formal_position[i].key, *v = m->actual_to_formal_position[i].value;
        if (!k) continue;
        fprintf(stderr, " a%d->f%d", k->last_is_positional() ? (int)Position2int(k->last()) : -1,
                (v && v->last_is_positional()) ? (int)Position2int(v->last()) : -1);
      }
      fprintf(stderr, " nactuals=%d\n", m->actuals.n);
    }
    qsort(m->default_args.v, m->default_args.n, sizeof(void *), compar_last_position);
    Fun *oldf = f;
    if (if1->callback->has_call_site_default(f)) {
      // One wrapper per call site (IFACallbacks::has_call_site_default).
      std::string key = std::to_string((uintptr_t)ast);
      for (MPosition *p : m->default_args.values()) key += "|" + std::to_string((uintptr_t)p);
      cchar *k = if1_cannonicalize_string(if1, key.c_str());
      Map<cchar *, Fun *> *sc = call_site_default_cache.get(f);
      if (!sc) call_site_default_cache.put(f, (sc = new Map<cchar *, Fun *>));
      if (!(fnew = sc->get(k))) {
        f = if1->callback->default_wrapper(f, m->default_args, ast);
        if (f) sc->put(k, f);
      } else
        f = fnew;
    } else {
      DefaultCache *c = f->default_cache;
      if (!c) c = f->default_cache = new DefaultCache;
      if (!(fnew = c->cache.get(&m->default_args))) {
        f = if1->callback->default_wrapper(f, m->default_args);
        if (f) c->cache.put(new Vec<MPosition *>(m->default_args), f);
      } else
        f = fnew;
    }
    if (!f || done_matches.set_in(f)) return 0;
    done_matches.set_add(f);
    Vec<MPosition *> defaults;
    defaults.move(m->default_args);
    m = build_PMatch(f, m);
    fixup_maps_for_defaults(m, oldf, defaults);
  }
  if (m->coercion_substitutions.n) {
    CoercionCache *c = f->coercion_cache;
    if (!c) c = f->coercion_cache = new CoercionCache;
    if (!(fnew = c->cache.get(&m->coercion_substitutions))) {
      f = if1->callback->coercion_wrapper(f, m->coercion_substitutions);
      if (f) c->cache.put(new CoercionMap(m->coercion_substitutions), f);
    } else
      f = fnew;
    if (!f || done_matches.set_in(f)) return 0;
    done_matches.set_add(f);
    m->coercion_substitutions.clear();
    m = build_PMatch(f, m);
  }
  if (m->promotion_substitutions.n) {
    PromotionCache *c = f->promotion_cache;
    if (!c) c = f->promotion_cache = new PromotionCache;
    if (!(fnew = c->cache.get(&m->promotion_substitutions))) {
      f = if1->callback->promotion_wrapper(f, m->promotion_substitutions);
      if (f) c->cache.put(new PromotionMap(m->promotion_substitutions), f);
    } else
      f = fnew;
    if (!f || done_matches.set_in(f)) return 0;
    done_matches.set_add(f);
    m->promotion_substitutions.clear();
    m = build_PMatch(f, m);
  }
  int order_change = 0;
  for (MPosition *p : f->positional_arg_positions) {
    MPosition *acp = to_actual(p, m);
    if (p != acp) order_change = 1;
    m->order_substitutions.put(p, acp);
  }
  if (order_change) {
    OrderCache *c = f->order_cache;
    if (!c) c = f->order_cache = new OrderCache;
    if (!(fnew = c->cache.get(&m->order_substitutions))) {
      f = if1->callback->order_wrapper(f, m->order_substitutions);
      if (f) c->cache.put(new OrderMap(m->order_substitutions), f);
    } else
      f = fnew;
    if (!f || done_matches.set_in(f)) return 0;
    done_matches.set_add(f);
    Map<MPosition *, MPosition *> order_substitutions;
    order_substitutions.move(m->order_substitutions);
    m = build_PMatch(f, m);
    fixup_maps(m, order_substitutions);
  } else
    m->order_substitutions.clear();
  return f;
}

void Matcher::instantiation_wrappers_and_partial_application(Vec<Fun *> &matches) {
  Vec<Fun *> new_matches, complete, done_matches;
  done_matches.set_union(matches);
  for (Fun *f : matches) {
    PMatch *m = match_map.get(f);
    if (!m->is_partial) f = build(m, done_matches);
    if (!f) continue;
    if (!m->is_partial) complete.set_add(f);
    if (f->is_generic && !m->is_partial)
      fail("instantiation failure for function '%s'", f->sym->name ? f->sym->name : "<unknown>");
    new_matches.set_add(f);
  }
  complete.set_to_vec();
  new_matches.set_to_vec();
  if (complete.n > 1) {
    type_violation(ATypeViolation_kind::DISPATCH_AMBIGUITY, arg0, arg0->out, send, new Vec<Fun *>(complete));
    is_error = 1;
  }
  matches.move(new_matches);
}

int Matcher::covers_formals(Fun *f, Vec<CreationSet *> &csargs, MPosition &p, int top_level) {
  // ROADMAP 6.1: a `*args` function (is_varargs) is covered like any other
  // -- every fixed formal needs an actual -- except that its rest formal
  // (the last positional) may be absent. Returning 1 outright here made the
  // bound-method reference `c.show` (callee + self only) a COMPLETE call:
  // show(self) was invoked on the spot and the later `c.show("b", 1, 2)`
  // had no closure to apply. It also skipped the `x.y` -> closure rule
  // below.
  // issues/182: so is every formal from the first starred one on: a
  // keyword-only formal and the `**kw` dict are bound by the signature
  // wrapper, which is what refuses a call that leaves one unbound.
  int star_pos = f->is_varargs ? f->star_pos() : 0;
  int result = 1;
  PMatch *m = match_map.get(f);
  Vec<MPosition *> formals;
  p.push(1);
  for (int i = 0; i < csargs.n; i++) {
    MPosition *cp = cannonicalize_to_formal(p, m);
    formals.set_add(cp);
    p.inc();
  }
  p.pop();
  for (int i = 0; i < f->arg_positions.n; i++) {
    MPosition *pp = f->arg_positions[i];
    if (pp->prefix_to_last(p) && pp->last_is_positional()) {
      if (formals.set_in(pp)) continue;
      if (star_pos && pp->pos.n == 1 && (int)Position2int(pp->last()) >= star_pos) continue;
      // issues/189: a call with a `*t` may bind any positional formal from
      // the tuple; the unpack wrapper's own call is what refuses one left
      // unbound, and fills the defaults.
      if (match_star_at && top_level && pp->pos.n == 1) continue;
      if (f->default_args.get(pp)) {
        m->default_args.add(pp);
        continue;
      }
      if (top_level && partial != Partial_NEVER)
        m->is_partial = 1;
      else
        result = 0;
    }
  }
  if (top_level && result) {
    // handle x.y(z) as ((#y, x), z) differently for paren vs. paren-less
    // methods
    if (partial == Partial_OK && !f->is_eager) m->is_partial = 1;
    // ensure that lazy Partial_OKs are returned as closures
    if (partial == Partial_NEVER && f->is_lazy && !is_closure) result = 0;
    // ensure that eager functions are not called from a closure
    if (f->is_eager && is_closure) result = 0;
  }
  return result;
}

static int unify_instantiated(Sym *generic_type, Sym *concrete_type, Map<Sym *, Sym *> &substitutions) {
  Sym *sym = concrete_type;
  while (sym != generic_type) {
    substitutions.map_union(sym->substitutions);
    sym = sym->instantiates;
    if (!sym) return 0;
  }
  return 1;
}

static int make_generic_substitution(IFAAST *ast, Sym *generic_type, Sym *concrete_type,
                                     Map<Sym *, Sym *> &substitutions) {
  Map<Sym *, Sym *> subs;
  if (unify_instantiated(generic_type, concrete_type, subs)) {
    for (int i = 0; i < subs.n; i++)
      if (!make_generic_substitution(ast, subs[i].key, subs.v[i].value, substitutions)) return 0;
  }
  Sym *old = substitutions.get(generic_type);
  if (old && old != concrete_type) {
    // conflicting generic variable substitutions
    return 0;
  }
  substitutions.put(generic_type, concrete_type);
  return 1;
}

static int unify_generic_type(Sym *formal, Sym *generic_type, Sym *actual, Sym *concrete_value,
                              Map<Sym *, Sym *> &substitutions, IFAAST *ast) {
  Sym *concrete_type = concrete_value->type;
  if (concrete_type == sym_nil_type) {
    Sym *gtype = substitutions.get(generic_type);
    if (!gtype) gtype = generic_type;
    if (gtype != sym_nil_type && gtype != sym_any->meta_type) return 0;
  }
  if (formal->is_generic) {
    if (generic_type == actual) return make_generic_substitution(ast, formal, actual, substitutions);
    if (concrete_type->is_meta_type) {
      if (!generic_type->is_meta_type) return 0;
      Sym *generic = 0;
      int bind_to_value = 0;
      if (!if1->callback->formal_to_generic(formal, &generic, &bind_to_value)) return 1;
      if (generic_type->specializers.set_in(concrete_type))
        return make_generic_substitution(ast, generic, concrete_value->meta_type, substitutions);
      return 0;
    }
    if (generic_type->specializers.set_in(concrete_type)) {
      Sym *generic = 0;
      int bind_to_value = 0;
      if (!if1->callback->formal_to_generic(formal, &generic, &bind_to_value)) return 1;
      return make_generic_substitution(ast, generic, bind_to_value ? concrete_value : concrete_type, substitutions);
    }
    if (generic_type->specializers.set_in(actual)) return make_generic_substitution(ast, formal, actual, substitutions);
    return 0;
  } else {
    Sym *type = substitutions.get(generic_type);
    if (!type) type = substitutions.get(generic_type->meta_type);
    if (type == concrete_type) return 1;
    if (concrete_type->instantiates == generic_type)
      if (make_generic_substitution(ast, generic_type, concrete_type, substitutions)) return 1;
    return 0;
  }
  if (generic_type == concrete_type) return 1;
  return 0;
}

static Sym *get_generic_type(Sym *formal) {
  Sym *formal_type = formal->must_specialize;
  if (formal->is_generic) {
    if (formal_type) return formal_type;
    return formal->type;
  }
  if (formal_type && formal_type->type_kind == Type_VARIABLE) return formal_type;
  if (formal_type && formal_type->is_generic) return formal_type;
  if (formal->type && formal->type->type_kind == Type_VARIABLE) return formal->type;
  return 0;
}

static void instantiate_formal_types(PMatch *m) {
  form_MPositionSym(x, m->formal_dispatch_types) {
    Sym *formal = m->fun->arg_syms.get(x->key);
    Sym *type = get_generic_type(formal);
    if (type) {
      Sym *generic = formal->is_generic ? formal : type;
      Sym *instantiated = if1->callback->instantiate(generic, m->generic_substitutions);
      if (instantiated) x->value = instantiated;
    }
  }
}

static int generic_substitutions(PMatch **am, MPosition &app, Vec<CreationSet *> &args, IFAAST *ast) {
  MPosition local_app(app);
  PMatch *m = *am;
  if (!m->fun->is_generic) return 1;
  local_app.push(1);
  for (int i = 0; i < args.n; i++) {
    MPosition *acpp = cannonicalize_mposition(local_app);
    MPosition *fcpp = to_formal(acpp, m);
    AVar *actual = m->actuals.get(acpp);
    CreationSet *cs = args[i];
    Sym *concrete_value = actual->var->sym->aspect ? actual->var->sym->aspect : cs->sym;
    Sym *formal = m->fun->arg_syms.get(fcpp);
    if (!formal && m->fun->is_varargs) goto Lnext;
    if (is_star_actual(acpp)) goto Lnext;
    {
      Sym *generic_type = get_generic_type(formal);
      if (generic_type) {
        if (!unify_generic_type(formal, generic_type, actual->var->sym, concrete_value, m->generic_substitutions, ast))
          return 0;
        instantiate_formal_types(m);
      }
    }
  Lnext:;
    local_app.inc();
  }
  if (m->fun->is_generic && !m->generic_substitutions.n && !m->is_partial)
    fail("unification failure for generic function '%s'", m->fun->sym->name ? m->fun->sym->name : "<unknown>");
  return 1;
}

static void coercion_uses(PMatch **am, MPosition &app, Vec<CreationSet *> &args) {
  PMatch *m = *am;
  app.push(1);
  for (int i = 0; i < args.n; i++) {
    MPosition *acpp = cannonicalize_mposition(app);
    MPosition *fcpp = to_formal(acpp, m);
    AVar *a = m->actuals.get(acpp);
    CreationSet *cs = args[i];
    Sym *concrete_type = a->var->sym->aspect ? a->var->sym->aspect : cs->sym;
    concrete_type = concrete_type->type;
    Sym *formal_type = m->formal_dispatch_types.get(fcpp);
    if (formal_type == concrete_type || (!formal_type && m->fun->is_varargs) || is_star_actual(acpp)) goto LnextArg;
    {
      Sym *coerced_type = if1->callback->coerce(concrete_type, formal_type);
      if (coerced_type && concrete_type != coerced_type) {
        m->coercion_substitutions.put(fcpp, concrete_type);
        m->formal_dispatch_types.put(fcpp, coerced_type);
      }
    }
  LnextArg:;
    app.inc();
  }
  app.pop();
}

static int verify_arg(Sym *actual, CreationSet *cs, PMatch *m, MPosition *fcpp) {
  if (m->promotion_substitutions.get(fcpp) || m->coercion_substitutions.get(fcpp)) return 1;
  Sym *formal_type = m->formal_dispatch_types.get(fcpp);
  if (!formal_type) return 1;
  Sym *actual_type = cs->sym;
  if (cs->sym == sym_nil_type && actual->aspect && sym_object->specializers.set_in(actual->aspect))
    actual_type = actual->aspect;
  if (formal_type != actual_type && !formal_type->specializers.set_in(actual_type->type)) return 0;
  return 1;
}

static int verify_args(PMatch *m, MPosition &app, Vec<CreationSet *> &args) {
  app.push(1);
  for (int i = 0; i < args.n; i++) {
    MPosition *acpp = cannonicalize_mposition(app);
    MPosition *fcpp = to_formal(acpp, m);
    AVar *a = m->actuals.get(acpp);
    CreationSet *cs = args[i];
    if (!verify_arg(a->var->sym, cs, m, fcpp)) {
      app.pop();
      return 0;
    }
    app.inc();
  }
  app.pop();
  return 1;
}

static void promotion_uses(PMatch **am, MPosition &app, Vec<CreationSet *> &args) {
  PMatch *m = *am;
  app.push(1);
  for (int i = 0; i < args.n; i++) {
    MPosition *acpp = cannonicalize_mposition(app);
    MPosition *fcpp = to_formal(acpp, m);
    AVar *a = m->actuals.get(acpp);
    CreationSet *cs = args[i];
    Sym *concrete_type = a->var->sym->aspect ? a->var->sym->aspect : cs->sym;
    concrete_type = concrete_type->type;
    Sym *formal_type = m->formal_dispatch_types.get(fcpp);
    if (formal_type == concrete_type || (!formal_type && m->fun->is_varargs) || is_star_actual(acpp)) goto LnextArg;
    {
      Sym *formal = m->fun->arg_syms.get(fcpp);
      Sym *promoted_type = if1->callback->promote(m->fun, formal, formal_type, concrete_type);
      if (promoted_type) {
        if (concrete_type != promoted_type) {
          m->promotion_substitutions.put(fcpp, promoted_type);
          m->formal_dispatch_types.put(fcpp, promoted_type);
        }
      }
    }
  LnextArg:;
    app.inc();
  }
  app.pop();
}

// clear out values needed only while considering a particular csargs
static void clear_match(PMatch *m) {
  m->order_substitutions.clear();
  m->default_args.clear();
  m->generic_substitutions.clear();
  m->coercion_substitutions.clear();
  m->promotion_substitutions.clear();
}

static void clear_matches(PMatchMap &match_map, Vec<Fun *> &funs) {
  for (Fun *f : funs) if (f)
    if (PMatch *m = match_map.get(f)) clear_match(m);
}

void Matcher::reverify_filters(Vec<Fun *> &matches) {
  Vec<Fun *> mm;
  mm.move(matches);
  for (Fun *f : mm) {
    PMatch *m = match_map.get(f);
    int ok = 1;
    for (MPosition *p : f->positional_arg_positions) {
      VecCreationSet *t = m->formal_sets.get(p);
      if (t) {
        Sym *m_type = dispatch_type(m->fun->arg_syms.get(p));
        Sym *actual = m->actuals.get(to_actual(p, m))->var->sym;
        auto keeps = [&](CreationSet *cs) -> bool {
          if (cs->sym == sym_nil_type && actual->aspect && sym_object->specializers.set_in(actual->aspect))
            return m_type->specializers.set_in(actual->aspect);
          if (m_type == cs->sym || m_type->specializers.set_in(cs->sym->type)) return true;
          // promotions can add to the dispatch table but do not specialize
          for (Sym *s : m_type->dispatch_types) if (s->specializers.set_in(cs->sym->type)) return true;
          return false;
        };
        // Rebuild the set only when something is dropped. It almost never
        // is, and the rebuild per leaf per position was a major allocator.
        bool drops = false, any = false;
        for (CreationSet *cs : *t) if (cs) {
          if (keeps(cs)) any = true;
          else drops = true;
        }
        if (!any) ok = 0;
        if (drops) {
          Vec<CreationSet *> newt;
          for (CreationSet *cs : *t) if (cs && keeps(cs)) newt.set_add(cs);
          t->move(newt);
        }
      }
    }
    if (ok) matches.add(f);
  }
}

void Matcher::find_best_cs_match(Vec<CreationSet *> &csargs, MPosition &app, Vec<Fun *> &local_matches,
                                 Vec<Fun *> &result, int top_level, Vec<Vec<CreationSet *> *> &cls) {
  log_dispatch_cs_match(*this, csargs, app, local_matches);
  Vec<PMatch *> covered;
  // collect the matches which cover the argument CreationSets
  for (Fun *f : local_matches) if (f) {
    PMatch *m = match_map.get(f);
    app.push(1);
    for (int i = 0; i < csargs.n; i++) {
      MPosition *acpp = cannonicalize_mposition(app);
      MPosition *fcpp = to_formal(acpp, m);
      VecCreationSet *t = m->actual_filters.get(acpp);
      Sym *formal = m->fun->arg_syms.get(fcpp);
      if ((!formal && f->is_varargs) || is_star_actual(acpp)) goto LnextCoverArg;
      // is each actual handled
      if (!t || !t->set_in(csargs[i])) {
        app.pop();
        goto LnextFun;
      }
      {
        Sym *formal_type = dispatch_type(formal);
        assert(formal_type);
        if (formal->is_exact_match) {
          if (csargs[i]->sym != formal_type && csargs[i]->sym->type != formal_type  // HACK FOR pre-instantiation
              && csargs[i]->sym->type->meta_type != formal_type                     // HACK FOR pre-instantiation
          ) {
            app.pop();
            goto LnextFun;
          }
        }
        if (formal->is_this) {
          if (csargs[i]->sym == sym_nil_type) {
            app.pop();
            goto LnextFun;
          }
        }
        m->formal_dispatch_types.put(fcpp, formal_type);
      }
    LnextCoverArg:;
      app.inc();
    }
    app.pop();
    // do they cover all the formals
    if (covers_formals(f, csargs, app, top_level)) covered.set_add(m);
  LnextFun:;
  }
  covered.set_to_vec();
  log(LOG_DISPATCH, "%d- cover_formals: %d\n", send->var->sym->id, covered.n);
  log_dispatch_matches(*this, covered);
  if (!covered.n) {
    if (top_level && vk) {
      Vec<Fun *> none;
      vk_leaf(*this, csargs, none);
    }
    return;
  }

  Vec<PMatch *> applicable;
  // record generic substitutions and point-wise applications
  for (int i = 0; i < covered.n; i++) {
    if (!generic_substitutions(&covered[i], app, csargs, ast)) continue;
    promotion_uses(&covered[i], app, csargs);
    coercion_uses(&covered[i], app, csargs);
    if (!verify_args(covered[i], app, csargs)) continue;
    applicable.add(covered[i]);
  }

  Vec<PMatch *> unsubsumed, subsumed;
  // eliminate those which are subsumed by some other function
  for (int i = 0; i < applicable.n; i++)
    if (applicable[i]) {
      if (subsumed.set_in(applicable[i])) continue;
      for (int j = i + 1; j < applicable.n; j++)
        if (applicable[j]) {
          switch (subsumes(applicable[i], applicable.v[j], app, csargs)) {
            case -1:
              subsumed.set_add(applicable[j]);
              break;
            case 0:
              break;
            case 1:
              goto LnextApplicable;
          }
        }
      unsubsumed.add(applicable[i]);
    LnextApplicable:;
    }
  log(LOG_DISPATCH, "%d- unsubsumed: %d\n", send->var->sym->id, unsubsumed.n);
  log_dispatch_matches(*this, unsubsumed);

  // for those remaining, check for ambiguities
  Vec<Fun *> matches, similar, done;
  for (int i = 0; i < unsubsumed.n; i++) {
    PMatch *x = unsubsumed[i];
    if (done.set_in(x->fun)) continue;
    similar.clear();
    similar.add(x->fun);
    for (int j = i + 1; j < unsubsumed.n; j++) {
      PMatch *y = unsubsumed[j];
      if (done.set_in(y->fun)) continue;
      app.push(1);
      for (int k = 0; k < csargs.n; k++) {
        Sym *xarg = x->fun->arg_syms.get(cannonicalize_to_formal(app, x));
        Sym *yarg = y->fun->arg_syms.get(cannonicalize_to_formal(app, y));
        Sym *xtype = dispatch_type(xarg);
        Sym *ytype = dispatch_type(yarg);
        if (xtype != ytype || xarg->is_pattern != yarg->is_pattern) goto LnextUnsubsumed;
        app.inc();
      }
      similar.add(y->fun);
      done.set_add(y->fun);
    LnextUnsubsumed:;
      app.pop();
    }
    log(LOG_DISPATCH, "%d- unambiguous: %d\n", send->var->sym->id, similar.n);

    // for similar functions recurse for patterns to check for subsumption and
    // ambiguities
    app.push(1);
    for (int i = 0; i < csargs.n; i++) {
      Sym *arg = similar[0]->arg_syms.get(cannonicalize_to_formal(app, match_map.get(similar.v[0])));
      if (!arg && similar[0]->is_varargs) goto LnextSimilarArg;
      if (is_star_actual(cannonicalize_mposition(app))) goto LnextSimilarArg;
      if (arg->is_pattern) {
        Vec<CreationSet *> local_csargs;
        Vec<Fun *> local_result;
        Vec<Vec<CreationSet *> *> local_cls;
        find_best_matches(csargs[i]->vars, local_csargs, similar, app, local_result, 0, local_cls);
        similar.copy(local_result);
      }
    LnextSimilarArg:;
      app.inc();
    }
    app.pop();
    matches.append(similar);
  }
  if (top_level && vk) vk_leaf(*this, csargs, matches);  // before wrappers replace the winners
  if (top_level) instantiation_wrappers_and_partial_application(matches);
  set_filters(csargs, app, matches, cls);
  // reverify_filters runs once per dispatch, in pattern_match, after every
  // leaf: see there.
  log(LOG_DISPATCH, "%d- destructure_level: %d matches: %d\n", send->var->sym->id, app.pos.n, matches.n);
  qsort_by_id(matches);
  log_dispatch_funs(*this, matches);
  result.set_union(matches);
  // Only this leaf's candidates were touched (covers_formals sets
  // default_args on the ones it tests, the *_uses steps substitutions on
  // the covered ones), so clear those. Sweeping all of match_map made every
  // leaf O(candidates): with one leaf per receiver class that is O(n^2) a
  // dispatch, and othello3's 830-way `flip_table[i].go()` spent most of its
  // pass there.
  // `matches` too: instantiation_wrappers_and_partial_application may have
  // replaced a candidate by a wrapper Fun with its own PMatch.
  clear_matches(match_map, local_matches);
  clear_matches(match_map, matches);
}

// Drop every candidate that some argument position can never cover: no
// CreationSet in that actual passes find_best_cs_match's per-position test
// (in the actual filter, exact-match, not nil for `this`). Such a candidate
// is never in `covered` for ANY combination, so removing it before
// find_best_matches cannot change the result -- but leaving it in can make
// the enumeration exponential. find_arg_matches re-admits a candidate a
// position rejected (its trailing set_union), and the ROADMAP 6.1 rule
// offers EVERY varargs function as a function value, so on
// shedskin_examples/doom `struct.pack(fmt, *args)` stayed a candidate for
// `BSPNode(...)` although position 0 rejects it. A varargs candidate bails
// the class collapse below to full enumeration: 13^6 combinations of six
// 13-wide arguments, 337 of doom's 346 compile seconds.
void Matcher::prune_uncoverable(Vec<AVar *> &args, MPosition &app, Vec<Fun *> &matches) {
  Vec<Fun *> keep;
  for (Fun *f : matches) if (f) {
    PMatch *m = match_map.get(f);
    bool coverable = true;
    if (m) {
      app.push(1);
      for (int i = 0; i < args.n && coverable; i++, app.inc()) {
        MPosition *acpp = cannonicalize_mposition(app);
        Sym *formal = m->fun->arg_syms.get(to_formal(acpp, m));
        if ((!formal && f->is_varargs) || is_star_actual(acpp)) continue;
        if (formal && formal->is_pattern) continue;  // decided recursively, not by this test
        VecCreationSet *t = m->actual_filters.get(acpp);
        Sym *ft = formal && formal->is_exact_match ? dispatch_type(formal) : nullptr;
        bool any = false;
        if (t && formal)
          for (CreationSet *cs : args[i]->out->sorted) {
            if (!t->set_in(cs)) continue;
            if (ft && cs->sym != ft && cs->sym->type != ft && cs->sym->type->meta_type != ft) continue;
            if (formal->is_this && cs->sym == sym_nil_type) continue;
            any = true;
            break;
          }
        if (!any) coverable = false;
      }
      app.pop();
    }
    if (coverable) keep.add(f);
  }
  matches.move(keep);
}

void Matcher::find_best_matches(Vec<AVar *> &args, Vec<CreationSet *> &csargs, Vec<Fun *> &matches, MPosition &app,
                                Vec<Fun *> &result, int top_level, Vec<Vec<CreationSet *> *> &cls, int iarg) {
  if (iarg >= args.n)
    find_best_cs_match(csargs, app, matches, result, top_level, cls);
  else {
    csargs.fill(iarg + 1);
    cls.fill(iarg + 1);
    cls[iarg] = nullptr;
    // Issue 037: this recursion enumerates the cartesian product of
    // per-argument CreationSets — exponential in arity x union
    // width. stereo's 13-argument numeric calls (each argument a
    // {constant-CS, base-type-CS} union) spent 98%+ of every FA
    // pass here, and pygasus/bh the same. For a SINGLE non-generic
    // candidate, dispatch cannot distinguish CSs that agree on the
    // three per-position tests find_best_cs_match applies
    // (actual-filter membership, is_exact_match verdict, is_this
    // verdict) — every downstream consumer (coercion/promotion/
    // verify) works on cs->sym->type, which the collapsed members
    // share via the filter test. So group this argument's CSs into
    // those dispatch-equivalence classes and recurse once per
    // class; set_filters expands the representative back to the
    // full class, making the outcome identical to full enumeration.
    //
    // Issue 033 S5 M1: extends the same collapsing to MULTIPLE live
    // candidates (pygasus's remaining pass-1 cost: 3-candidate
    // `_exec`-shaped sends, product not sum across arity). Two CSs
    // at this position are interchangeable for every remaining leaf
    // computation iff, for EVERY live candidate, they get the same
    // accept/exact/this verdict (find_best_cs_match's three
    // per-position tests, reused verbatim below) AND share
    // cs->sym->type (coercion_uses/promotion_uses/verify_args key on
    // it; a differing type can produce a differing coercion decision
    // even when accept/exact/this agree). When two live candidates'
    // formal dispatch types DIFFER at this position, `subsumes_arg`
    // additionally reads the raw `cs->sym` (not just ->type) for its
    // priority checks, so the raw symbol must also match within a
    // class in that case. Any candidate with a pattern/varargs/
    // missing formal at this position, or any generic candidate,
    // bails the WHOLE position out to full enumeration — same
    // conservatism as the single-candidate guard above.
    Fun *single = nullptr;
    int nmat = 0;
    for (Fun *f : matches) if (f) {
      single = f;
      if (++nmat > 1) break;
    }
    if (nmat == 1 && !single->is_generic && args[iarg]->out->sorted.n > 1) {
      PMatch *m = match_map.get(single);
      MPosition lp(app);
      lp.push(1);
      for (int k = 0; k < iarg; k++) lp.inc();
      MPosition *acpp = cannonicalize_mposition(lp);
      MPosition *fcpp = m ? to_formal(acpp, m) : nullptr;
      Sym *formal = m ? m->fun->arg_syms.get(fcpp) : nullptr;
      if (m && formal && !formal->is_pattern) {
        VecCreationSet *t = m->actual_filters.get(acpp);
        Sym *ft = formal->is_exact_match ? dispatch_type(formal) : nullptr;
        // The single viable class: CSs that pass every per-position
        // coverage test the leaf applies. Any combination containing
        // a non-viable CS makes `covered` empty in
        // find_best_cs_match, which returns BEFORE set_filters — a
        // provably effect-free evaluation — so non-viable classes
        // are not enumerated at all. (Enumerating them was the
        // residual blowup on pygasus: with mixed types
        // mid-convergence each position also carried a rejected
        // class, and the 2^arity rejected combinations produced
        // millions of cover_formals:0 leaves per pass.)
        Vec<CreationSet *> *viable = nullptr;
        for (CreationSet *cs : args[iarg]->out->sorted) {
          bool ok = (t && t->set_in(cs)) &&
                    (!ft || (cs->sym == ft || cs->sym->type == ft || cs->sym->type->meta_type == ft)) &&
                    !(formal->is_this && cs->sym == sym_nil_type);
          if (ok) {
            if (!viable) viable = new Vec<CreationSet *>;
            viable->add(cs);
          }
        }
        if (viable) {
          csargs[iarg] = viable->v[0];
          cls[iarg] = viable->n > 1 ? viable : nullptr;
          find_best_matches(args, csargs, matches, app, result, top_level, cls, iarg + 1);
          cls[iarg] = nullptr;
        }
        // no viable CS at this position: no combination through
        // here can match — prune the whole subtree.
        return;
      }
    }
    // The votes below are a 64-bit mask, one bit per candidate, so this
    // collapse needs the REAL candidate count. `nmat` stops counting at 2
    // (all the single-candidate test needs), which let it run with 800
    // candidates on othello3: `1ull << ci` past 63 is undefined (x86 wraps
    // the shift), so CreationSets with different candidate sets could share
    // a class, and the per-CS candidate scan made each dispatch O(n^2).
    // Above 64, the indexed enumeration below takes over.
    int ncand = 0;
    for (Fun *f : matches) if (f) ncand++;
    if (nmat > 1 && args[iarg]->out->sorted.n > 1 && ncand <= 64) {
      struct Cand {
        PMatch *m;
        Fun *f;
        Sym *formal;
        VecCreationSet *t;
        Sym *ft;
      };
      Vec<Cand> cands;
      bool bail = false;
      bool dispatch_types_differ = false;
      bool all_untyped = true;
      Sym *first_fdt = nullptr;
      MPosition lp(app);
      lp.push(1);
      for (int k = 0; k < iarg; k++) lp.inc();
      MPosition *acpp = cannonicalize_mposition(lp);
      for (Fun *f : matches) if (f) {
        if (f->is_generic) { bail = true; break; }
        PMatch *m = match_map.get(f);
        MPosition *fcpp = m ? to_formal(acpp, m) : nullptr;
        Sym *formal = fcpp ? f->arg_syms.get(fcpp) : nullptr;
        if (!m || !formal || formal->is_pattern) { bail = true; break; }
        Sym *fdt = dispatch_type(formal);
        if (!first_fdt) first_fdt = fdt;
        else if (fdt != first_fdt) dispatch_types_differ = true;
        if (fdt != sym_any) all_untyped = false;
        Cand c;
        c.m = m;
        c.f = f;
        c.formal = formal;
        c.t = m->actual_filters.get(acpp);
        c.ft = formal->is_exact_match ? dispatch_type(formal) : nullptr;
        cands.add(c);
      }
      if (!bail) {
        struct MCClass {
          uint64_t votes;
          Sym *type;
          Sym *raw;
          uint64_t vkey;
          Vec<CreationSet *> *members;
        };
        Vec<MCClass> classes;
        // ifa/207: with the verdict key the class is (votes, key), where
        // the key is computed from what the leaf reads of a member (see
        // vk_collapse_key). The type and the raw Sym below are the older,
        // coarser stand-ins for that: they keep apart members the leaf
        // cannot tell apart, and where the candidates' formal types differ
        // (`a == b`, with int's, str's and object's `__eq__` live) the raw
        // Sym made every class its own leaf: othello3's 888 x 888 `__eq__`
        // ran 701 406 leaves a dispatch, 1 to 4 s each.
        bool use_vkey = vkcollapse_mode() != 0;
        uint64_t digest = 29;
        Fun *vfuns[64];
        Sym *vformals[64];
        if (use_vkey)
          for (int ci = 0; ci < cands.n; ci++) digest = vk_mix(vk_mix(digest, cands[ci].f->id), cands[ci].formal->id);
        std::unordered_map<uint64_t, int> class_of;
        for (CreationSet *cs : args[iarg]->out->sorted) {
          uint64_t votes = 0;
          bool any_viable = false;
          for (int ci = 0; ci < cands.n; ci++) {
            Cand &c = cands[ci];
            bool ok = (c.t && c.t->set_in(cs)) &&
                      (!c.ft || (cs->sym == c.ft || cs->sym->type == c.ft || cs->sym->type->meta_type == c.ft)) &&
                      !(c.formal->is_this && cs->sym == sym_nil_type);
            if (ok) { votes |= (1ull << ci); any_viable = true; }
          }
          // Globally non-viable: no live candidate can cover this CS
          // at this position, so no combination through it can
          // match at all (find_best_cs_match's `covered` would be
          // empty for every candidate) — prune it here rather than
          // recursing into a provably effect-free subtree.
          if (!any_viable) continue;
          // The type is part of the key because the leaf's coercion,
          // promotion and verify steps read cs->sym->type. When every live
          // candidate's formal here is untyped (dispatch type sym_any),
          // none of them can tell this CS's type from another's:
          // coercion_uses and promotion_uses ask the callbacks about a
          // coercion TO sym_any, and verify_arg accepts any type that
          // sym_any's specializers contain. Then two CSs with the same
          // votes are interchangeable for the leaf, and keying on the type
          // only multiplies the enumeration: `a == b` over a 48-way union
          // at both positions was 12 receiver classes x 12 argument types
          // = 144 leaves for an 11-way single dispatch (plcfrs). A CS whose
          // type verify_arg could reject keeps its type in the key, and so
          // does nil, which verify_arg special-cases.
          Sym *type = cs->sym->type;
          if (all_untyped && cs->sym != sym_nil_type &&
              (type == sym_any || sym_any->specializers.set_in(type)))
            type = nullptr;
          Sym *raw = dispatch_types_differ ? cs->sym : nullptr;
          uint64_t vkey = 0;
          int found = -1;
          if (use_vkey) {
            int nv = 0;
            for (int ci = 0; ci < cands.n; ci++)
              if (votes & (1ull << ci)) vfuns[nv] = cands[ci].f, vformals[nv++] = cands[ci].formal;
            vkey = vk_collapse_key(args[iarg], cs, digest, votes, vfuns, vformals, nv);
            type = raw = nullptr;
            auto r = class_of.emplace(vk_mix(vkey, votes), classes.n);
            if (!r.second) {
              found = r.first->second;
              if (classes[found].votes != votes || classes[found].vkey != vkey) found = -1;  // a hash collision
            }
          }
          if (found < 0)
            for (int ki = 0; ki < classes.n; ki++)
              if (classes[ki].votes == votes && classes[ki].type == type && classes[ki].raw == raw &&
                  classes[ki].vkey == vkey) { found = ki; break; }
          if (found >= 0)
            classes[found].members->add(cs);
          else {
            MCClass k;
            k.votes = votes;
            k.type = type;
            k.raw = raw;
            k.vkey = vkey;
            k.members = new Vec<CreationSet *>;
            k.members->add(cs);
            classes.add(k);
          }
        }
        for (int ki = 0; ki < classes.n; ki++) {
          csargs[iarg] = classes[ki].members->v[0];
          cls[iarg] = classes[ki].members->n > 1 ? classes[ki].members : nullptr;
          find_best_matches(args, csargs, matches, app, result, top_level, cls, iarg + 1);
          cls[iarg] = nullptr;
        }
        return;
      }
      // bail: any candidate has a pattern/varargs/missing formal, or
      // is generic — fall through to full enumeration below.
    }
    // othello3 (shedskin_examples): full enumeration hands EVERY live
    // candidate to every leaf, and find_best_cs_match then walks all of
    // them to find the few whose actual filter holds this CS. A receiver
    // that is a union of n classes, each with its own override, is n
    // leaves of n candidates: O(n^2) per dispatch. The union grows one
    // CreationSet at a time and each growth re-dispatches (a new AType
    // misses the match cache), so the pass costs O(n^3) -- 830 Flip
    // subclasses ran past the 120 s ifa/057 stall guard in pass 1. (Above
    // 64 candidates the collapse just above does not run: its votes are a
    // 64-bit mask.)
    //
    // So index the candidates by the CreationSets their filters hold at
    // this position, once, and give each leaf only those that can cover
    // its CS -- exactly the ones find_best_cs_match's coverage test keeps:
    // the filter holds the CS, or the candidate is varargs with no formal
    // here. Indices keep each leaf's candidates in `matches` order.
    if (ncand > 8 && args[iarg]->out->sorted.n > 1) {
      MPosition lp(app);
      lp.push(1);
      for (int k = 0; k < iarg; k++) lp.inc();
      MPosition *acpp = cannonicalize_mposition(lp);
      Map<CreationSet *, Vec<int> *> by_cs;
      Vec<int> always;
      for (int fi = 0; fi < matches.n; fi++) {
        Fun *f = matches.v[fi];
        if (!f) continue;
        PMatch *m = match_map.get(f);
        if (!m) continue;  // find_best_cs_match skips it too (no PMatch)
        Sym *formal = f->arg_syms.get(to_formal(acpp, m));
        if ((!formal && f->is_varargs) || is_star_actual(acpp)) {
          always.add(fi);
          continue;
        }
        VecCreationSet *t = m->actual_filters.get(acpp);
        if (!t) continue;
        for (CreationSet *fcs : *t) if (fcs) {
          Vec<int> *v = by_cs.get(fcs);
          if (!v) by_cs.put(fcs, (v = new Vec<int>));
          v->add(fi);
        }
      }
      for (CreationSet *cs : args[iarg]->out->sorted) {
        Vec<int> *v = by_cs.get(cs);
        Vec<Fun *> sub;
        int a = 0, b = 0, na = always.n, nb = v ? v->n : 0;
        while (a < na || b < nb) {
          int x = (b >= nb || (a < na && always.v[a] < v->v[b])) ? always.v[a++] : v->v[b++];
          sub.add(matches.v[x]);
        }
        if (!sub.n) continue;  // no candidate covers this CS: an effect-free subtree
        csargs[iarg] = cs;
        find_best_matches(args, csargs, sub, app, result, top_level, cls, iarg + 1);
      }
      return;
    }
    for (CreationSet *cs : args[iarg]->out->sorted) {
      csargs[iarg] = cs;
      find_best_matches(args, csargs, matches, app, result, top_level, cls, iarg + 1);
    }
  }
}

// issues/196: a match cache entry's Matches, interned. A send keeps one entry
// per type state it has dispatched on, for the whole convergence, and each
// held its own copy of every Match: on shedskin 47.8 M copies, 7.3 GB of the
// live heap, of which a sample was ~160x duplicates (othello3: 862 distinct
// in 137 K). The stored Matches are read-only -- every path that hands one out
// or extends it copies first -- so entries can share one per content.
// visibility_points is left empty: nothing reads it (it is only copied and
// merged). The table is a plib Map, so the collector sees the Matches it holds.
static Map<void *, Vec<Match *> *> cached_match_table;
static bool same_cached_match(Match *a, Match *b) {
  if (a->fun != b->fun || a->is_partial != b->is_partial) return false;
  if (a->formal_filters.count() != b->formal_filters.count()) return false;
  form_MPositionAType(x, a->formal_filters) if (b->formal_filters.get(x->key) != x->value) return false;
  return true;
}
static Match *intern_cached_match(Match *m) {
  uint64_t h = 0;
  form_MPositionAType(x, m->formal_filters) h += mc_mix(mc_mix(7, (uintptr_t)x->key), (uintptr_t)x->value);
  h = mc_mix(mc_mix(h, (uintptr_t)m->fun), m->is_partial);
  void *k = mc_key(h);
  Vec<Match *> *b = cached_match_table.get(k);
  if (!b) cached_match_table.put(k, (b = new Vec<Match *>));
  for (Match *c : *b) if (same_cached_match(c, m)) return c;
  Match *c = new Match(m->fun);
  c->is_partial = m->is_partial;
  c->formal_filters.copy(m->formal_filters);
  b->add(c);
  return c;
}

static void *dispatch_memo_key(Vec<AVar *> &args);
void Matcher::cannonicalize_matches(Vec<Fun *> &partial_matches, int is_closure, Partial_kind partial,
                                    Vec<Match *> &matches, PNode *visibility_point, Vec<AVar *> &args) {
  partial_matches.set_to_vec();
  qsort_by_id(partial_matches);
  for (Fun *f : partial_matches) {
    PMatch *pm = match_map.get(f);
    Match *m = pm->cache_copy();  // canonicalizes the filters
    assert(m->fun == f);
    m->visibility_points.set_add(visibility_point);
    matches.add(m);
  }
  extern bool incmatch_no_record;
  if (!is_error && !incmatch_no_record) {
    MatchCache *mc = send->match_cache;
    if (!mc) mc = send->match_cache = new MatchCache;
    MatchCacheEntry *e = new MatchCacheEntry(is_closure, partial, visibility_point);
    e->all_args.copy(all_args);
    for (AVar *a : args) e->top_out.add(a->out);
    mc->insert(e);
    mc->last_by_args.put(dispatch_memo_key(args), e);
    for (Match *m : matches) e->add(intern_cached_match(m));
    if (uses_dispatch_arity) e->arity_epoch = dispatch_arity_epoch;
  }
}

static void log_dispatch_pattern_match(Vec<Fun *> *visible, Vec<Fun *> &fnvalues, AVar *send) {
  if (visible)
    log(LOG_DISPATCH, "%d- pass: %d visible: %d, fn values: %d\n", send->var->sym->id, analysis_pass, visible->count(),
        fnvalues.count());
  else
    log(LOG_DISPATCH, "%d- pass: %d visible: ALL\n", send->var->sym->id, analysis_pass);
}

static void find_visible_functions(Vec<AVar *> &args, PNode *visibility_point, Vec<Fun *> **visible_functions,
                                   Vec<Fun *> &function_values) {
  AVar *aarg0 = args[0];
  *visible_functions = 0;
  Vec<Fun *> *visible = 0;
  // use summary information from previous analysis iterations to restrict the
  // search
  if (aarg0->out->n == 1 && aarg0->out->v[0]->sym->fun) {
    function_values.set_add(aarg0->out->v[0]->sym->fun);
    *visible_functions = new Vec<Fun *>;
    return;
  } else {
    // NULL ast → IFAAST::visible_functions default behavior (return
    // NULL, meaning "all funs are visible"). The test harness's .ir
    // fixtures don't construct AST nodes; without this guard, FA
    // crashes the moment dispatch is attempted from a typed SEND.
    IFAAST *vp_ast = visibility_point->code ? visibility_point->code->ast : NULL;
    if (aarg0->out->n == 1) {
      visible = vp_ast ? vp_ast->visible_functions(aarg0->out->v[0]->sym) : NULL;
    } else {
      for (CreationSet *cs : aarg0->out->sorted) {
        if (cs->sym->fun)
          function_values.set_add(cs->sym->fun);
        else {
          Vec<Fun *> *v = vp_ast ? vp_ast->visible_functions(cs->sym) : NULL;
          if (v) {
            if (!*visible_functions) *visible_functions = new Vec<Fun *>;
            (*visible_functions)->set_union(*v);
          }
        }
      }
    }
    Vec<Fun *> tmp;
    if (visible)  // needs to be copied
      *visible_functions = new Vec<Fun *>;
    else {
      if (*visible_functions) tmp.move(**visible_functions);
      visible = &tmp;
    }
    for (Fun *f : *visible) if (f) {
      if (f->is_varargs)
        function_values.set_add(f);
      else
        (*visible_functions)->set_add(f);
    }
    // ROADMAP 6.1: when EVERY function is visible (`*visible_functions`
    // null), candidates come from the per-position dispatch tables, which
    // have no entry past a function's last formal -- so a `*args` METHOD
    // (dispatched by selector, not by function value) was never a candidate
    // for a call with surplus arguments. Offer the variadic functions as
    // function values too; pattern_match_arg still type-checks every
    // position they do have, starting with the selector.
    if (!*visible_functions)
      for (Fun *f : varargs_funs) if (f) function_values.set_add(f);
  }
}

static Map<PNode *, UnexpectedKeyword *> unexpected_keywords;
UnexpectedKeyword *unexpected_keyword_at(PNode *send_pnode) {
  return send_pnode ? unexpected_keywords.get(send_pnode) : nullptr;
}

static int incomplete_call(Vec<AVar *> &args, AVar *send) {
  for (AVar *av : args) {
    if (!av->out->n) {
      av->arg_of_send.add(send);
      return 1;
    }
  }
  return 0;
}

static void get_all_args(AVar *a, MapMPositionAType &all_args, MapMPositionAVar &all_avars, Vec<MPosition *> &ps,
                         MPosition &p) {
  MPosition *cp = cannonicalize_mposition(p);
  if (!ps.set_in(cp)) return;
  all_avars.put(cp, a);
  add_all_args(all_args, cp, a->out);
  // ifa/186: the child position depends only on the member index, not on
  // the CreationSet, so ask once per index whether it is wanted. Walking
  // every CS of a wide union and canonicalizing each member's position, to
  // discard almost all of them, was most of a match-cache lookup. Per key,
  // CreationSets are still visited in `sorted` order.
  int nvars = 0;
  for (CreationSet *cs : a->out->sorted) if (cs->vars.n > nvars) nvars = cs->vars.n;
  for (int i = 0; i < nvars; i++) {
    p.push(i + 1);
    if (ps.set_in(cannonicalize_mposition(p)))
      for (CreationSet *cs : a->out->sorted)
        if (i < cs->vars.n) get_all_args(cs->vars[i], all_args, all_avars, ps, p);
    p.pop();
  }
}

static void get_all_args(Vec<AVar *> &args, MapMPositionAType &all_args, MapMPositionAVar &all_avars,
                         Vec<MPosition *> &ps) {
  MPosition p;
  p.push(1);
  for (AVar *a : args) {
    get_all_args(a, all_args, all_avars, ps, p);
    p.inc();
  }
}

static void *mc_entry_key(int is_closure, Partial_kind partial, PNode *visibility_point, AType **outs, int n) {
  uint64_t h = mc_mix(mc_mix(mc_mix(1469598103934665603ULL, is_closure), partial), (uintptr_t)visibility_point);
  for (int i = 0; i < n; i++) h = mc_mix(h, (uintptr_t)outs[i]);
  return mc_key(h);
}

// Entries are inserted after top_out is filled.
void MatchCache::insert(MatchCacheEntry *e) {
  add(e);
  void *k = mc_entry_key(e->is_closure, e->partial, e->visibility_point, e->top_out.v, e->top_out.n);
  Vec<MatchCacheEntry *> *b = index.get(k);
  if (!b) index.put(k, (b = new Vec<MatchCacheEntry *>));
  b->add(e);
}

// issues/196 probe (PYC_DBG_HEAPLIVE): what one send's match cache holds,
// added into n[] (counts) and bytes[] (GC object sizes):
//   [0] entries  [1] Match copies  [2] 207 memos  [3] index buckets + the cache itself
// With hl_known set, every object sized is recorded under the category hl_cat
// (the first category to claim it wins), and an object already claimed counts
// 0, so shared objects are not counted twice.
std::unordered_map<void *, int> *hl_known = nullptr;
int hl_cat = 0;
size_t gc_obj_bytes(const void *p) {
  if (!p || GC_base((void *)p) != p) return 0;
  if (hl_known && !hl_known->emplace((void *)p, hl_cat).second) return 0;
  return GC_size((void *)p);
}
template <class V>
static size_t vec_bytes(V &v) {
  return v.v != v.e ? gc_obj_bytes(v.v) : 0;
}
// Entries by age at this census: [0] made this pass, [1] older and hit this
// pass, [2] last hit 1 pass ago, [3] 2-4 ago, [4] 5+ ago; with their Matches.
long mc_age_n[5], mc_age_matches[5];
// Matches sampled 1 in 16 by content hash (fun, filters, partial), and how
// many distinct contents the sample holds: the interning ratio.
long mc_sample_n;
std::unordered_map<uint64_t, int> *mc_sample_distinct;
void match_cache_census(AVar *send, long *n, long *bytes) {
  MatchCache *mc = send->match_cache;
  if (!mc) return;
  int saved_cat = hl_cat;
  for (MatchCacheEntry *e : *mc) {
    if (!e) continue;
    int age = e->made_epoch == mc_pass_epoch ? 0 : e->hit_epoch == mc_pass_epoch ? 1
              : mc_pass_epoch - e->hit_epoch == 1 ? 2 : mc_pass_epoch - e->hit_epoch <= 4 ? 3 : 4;
    mc_age_n[age]++, mc_age_matches[age] += e->n;
    if (mc_sample_distinct)
      for (Match *m : *e) {
        if (!m) continue;
        uint64_t h = mc_mix(mc_mix(1469598103934665603ULL, (uintptr_t)m->fun), m->is_partial);
        form_MPositionAType(x, m->formal_filters) h = mc_mix(mc_mix(h, (uintptr_t)x->key), (uintptr_t)x->value);
        if ((h >> 7) % 16) continue;
        mc_sample_n++;
        (*mc_sample_distinct)[h]++;
      }
    n[0]++;
    hl_cat = 10;
    bytes[0] += gc_obj_bytes(e) + vec_bytes(*e) + vec_bytes(e->all_args) + vec_bytes(e->top_out);
    for (Match *m : *e) {
      if (!m) continue;
      n[1]++;
      hl_cat = 11;
      bytes[1] += gc_obj_bytes(m) + vec_bytes(m->formal_filters) + vec_bytes(m->visibility_points);
    }
  }
  for (auto &me : mc->memo) {
    if (!me.key || !me.value) continue;
    n[2]++;
    hl_cat = 12;
    bytes[2] += gc_obj_bytes(me.value) + vec_bytes(me.value->args) + vec_bytes(me.value->outs);
  }
  hl_cat = 12;
  bytes[2] += vec_bytes(mc->memo);
  hl_cat = 13;
  for (auto &ie : mc->index) {
    if (!ie.key || !ie.value) continue;
    n[3]++;
    bytes[3] += gc_obj_bytes(ie.value) + vec_bytes(*ie.value);
  }
  bytes[3] += gc_obj_bytes(mc) + vec_bytes(*mc) + vec_bytes(mc->index);
  hl_cat = saved_cat;
}

// issues/196: drop the entries of one send that were neither made nor hit in
// the last K passes (K = 2 by default; PYC_MC_EVICT=K, 0 keeps everything, as
// issue 033 S4-E did). The cache never lies (a stale entry misses), so this
// changes time, never results. Measured: on othello3's last pass 88% of
// entries, and on shedskin before its split 95%, had not answered a lookup in
// 5 or more passes; a pass repeats the previous pass's type-growth sequence,
// so what it hits was made or hit one pass before, and K = 2 cost othello3 no
// time while dropping 299 K entries.
long match_cache_evict(AVar *send, int min_epoch) {
  MatchCache *mc = send->match_cache;
  if (!mc) return 0;
  // A base for incremental matching is only good within one flow run; and a
  // dropped entry must not stay reachable through this map.
  mc->last_by_args.clear();
  for (auto &x : mc->last_by_args.e) x = {};
  long dropped = 0;
  for (MatchCacheEntry *e : *mc) if (e && e->hit_epoch < min_epoch) dropped++;
  if (!dropped) return 0;
  Vec<MatchCacheEntry *> keep;
  for (MatchCacheEntry *e : *mc) if (e && e->hit_epoch >= min_epoch) keep.add(e);
  mc->clear();
  mc->index.clear();
  // Vec::clear leaves the inline e[] slots as they were, and the collector
  // scans them: a send with at most VEC_INTEGRAL_SIZE entries kept every
  // dropped one alive (othello3: +300 K reachable 256-byte objects, more
  // than the eviction saved).
  for (auto &x : mc->e) x = nullptr;
  for (auto &x : mc->index.e) x = {};
  for (MatchCacheEntry *e : keep) mc->insert(e);
  return dropped;
}

static int match_cache_hit(Vec<AVar *> &args, AVar *send, int is_closure, Partial_kind partial, PNode *visibility_point,
                           Vec<Match *> &matches) {
  MatchCache *m = send->match_cache;
  if (!m) return 0;
  // Issue 033 S4-E: with the cache surviving across passes, a send
  // accumulates one entry per distinct type-state, and this lookup is on
  // the hot path (every send re-fires through the same monotone
  // type-growth sequence every pass). ifa/207: so the entries are found by
  // a hash of the top-level types, not by scanning them. The bucket is
  // still compared field by field, since a hash can collide, and then
  // validated on the nested positions: a nested CS var's type can change
  // under an unchanged top-level AType. At most one entry can fully
  // validate (entries are only added on a miss).
  AType *outs[args.n ? args.n : 1];
  for (int i = 0; i < args.n; i++) outs[i] = args.v[i]->out;
  Vec<MatchCacheEntry *> *bucket = m->index.get(mc_entry_key(is_closure, partial, visibility_point, outs, args.n));
  if (!bucket) return 0;
  Vec<MatchCacheEntry *> entries;
  for (MatchCacheEntry *e : *bucket) {
    if (e->is_closure != is_closure) continue;
    if (e->partial != partial) continue;
    if (e->visibility_point != visibility_point) continue;
    if (e->top_out.n != args.n) continue;
    if (e->arity_epoch >= 0 && e->arity_epoch != dispatch_arity_epoch) continue;
    bool top_ok = true;
    for (int i = 0; i < args.n; i++)
      if (e->top_out.v[i] != outs[i]) {
        top_ok = false;
        break;
      }
    if (!top_ok) continue;
    entries.add(e);
  }
  if (!entries.n) return 0;
  MapMPositionAType all_args;
  MapMPositionAVar all_avars;
  Vec<MPosition *> ps;
  for (MatchCacheEntry *e : entries) form_MPositionAType(x, e->all_args) ps.set_add(x->key);
  get_all_args(args, all_args, all_avars, ps);
  for (MatchCacheEntry *e : entries) {
    form_MPositionAType(x, e->all_args) if (x->value != all_args.get(x->key)) goto Lfail;
    log(LOG_DISPATCH, "%d- pass: %d hits: %d\n", send->var->sym->id, analysis_pass, e->n);
    e->hit_epoch = mc_pass_epoch;
    form_MPositionAType(x, e->all_args) all_avars.get(x->key)->arg_of_send.add(send);
    for (Match *mm : *e) {
      log(LOG_DISPATCH, "%d- hit: %d\n", send->var->sym->id, mm->fun->sym->id);
      matches.add(new Match(*mm));
    }
    return 1;
  Lfail:;
  }
  return 0;
}

// ifa/207: a dispatch whose inputs are what they were at the last dispatch
// of the same argument tuple, in the same flow run, decides nothing: the
// matcher is a function of the argument types, and the edges it would make
// exist. 74% of othello3's dispatches were these (157 s), most of them from
// a member read, which dispatches once per receiver member whenever any one
// member's type moves. Returns 1 and the remembered result in *ret.
//
// Not used when the last dispatch read a nested position (a pattern
// formal), since the top-level types do not then determine it.
//
// Returns 2 for the WITNESS rule. A dispatch (function value, receiver)
// whose matches are all partial makes no edges, so all it decides is whether
// a match exists, and that is monotone in the receiver: the matcher's result
// decomposes over combinations of argument members (207, IFA_INCMATCH), so a
// combination that won keeps winning whatever joins the union. The memo
// keeps one receiver member W from the match's filter. While the function
// value is the same type and W is in the receiver, the answer is still "a
// partial match". Whether a match is partial depends on the function alone,
// so no later match of that function makes an edge either. This holds
// across flow runs, since it reads types only. It is what a member read on
// a wide receiver needs: othello3's `x.go()` has 894 receiver classes, each
// with its own `go`, and asked the 894 questions again, each over all 894
// members, every time the receiver gained one.
static void *dispatch_memo_key(Vec<AVar *> &args) {
  uint64_t h = 1469598103934665603ULL;
  for (AVar *a : args) h = mc_mix(h, (uintptr_t)a);
  return mc_key(h);
}
int dispatch_unchanged(Vec<AVar *> &args, AVar *send, int is_closure, Partial_kind partial, PNode *visibility_point,
                       int *ret) {
  dispatch_read_nested = false;  // the dispatch that follows a 0 sets it
  MatchCache *mc = send->match_cache;
  if (!mc) return 0;
  DispatchMemo *d = mc->memo.get(dispatch_memo_key(args));
  if (!d || d->is_closure != is_closure || d->partial != partial || d->visibility_point != visibility_point ||
      d->args.n != args.n)
    return 0;
  for (int i = 0; i < args.n; i++)
    if (d->args.v[i] != args.v[i]) return 0;
  if (d->generation == standing_generation && d->arity_epoch == dispatch_arity_epoch) {
    bool same = true;
    for (int i = 0; same && i < args.n; i++) same = d->outs.v[i] == args.v[i]->out;
    if (same) return *ret = d->ret, 1;
  }
  if (d->witness && d->witness_arity_epoch == dispatch_arity_epoch && args.n == 2 && args.v[0]->out == d->witness_fun &&
      args.v[1]->out->in(d->witness))
    return *ret = 1, 2;
  return 0;
}
void dispatch_remember(Vec<AVar *> &args, AVar *send, int is_closure, Partial_kind partial, PNode *visibility_point,
                       int ret, Vec<Match *> *matches) {
  MatchCache *mc = send->match_cache;
  if (!mc) mc = send->match_cache = new MatchCache;
  void *k = dispatch_memo_key(args);
  DispatchMemo *d = mc->memo.get(k);
  if (dispatch_read_nested) {
    if (d) d->generation = -1, d->witness = nullptr;
    return;
  }
  if (!d) mc->memo.put(k, (d = new DispatchMemo));
  d->generation = standing_generation;
  d->arity_epoch = dispatch_arity_epoch;
  d->is_closure = is_closure;
  d->partial = partial;
  d->visibility_point = visibility_point;
  d->ret = ret;
  d->args.copy(args);
  d->outs.clear();
  for (AVar *a : args) d->outs.add(a->out);
  if (!matches) return;  // answered by the witness or the standing path: the witness stands
  d->witness = nullptr;
  if (ret != 1 || args.n != 2 || args.v[0]->out->sorted.n != 1) return;
  for (Match *mm : *matches) if (!mm->is_partial) return;
  for (Match *mm : *matches) form_MPositionAType(x, mm->formal_filters) {
    if (!x->value || x->key->pos.n != 1 || !x->key->last_is_positional()) continue;
    if ((int)Position2int(x->key->last()) - 1 != 1) continue;
    for (CreationSet *cs : x->value->sorted) if (cs && args.v[1]->out->in(cs)) {
      d->witness = cs;
      d->witness_fun = args.v[0]->out;
      d->witness_arity_epoch = dispatch_arity_epoch;
      return;
    }
  }
}

// ifa/207: incremental matching, ON by default since 2026-12-14
// (IFA_INCMATCH=0 off, =2 check against the full matcher on every dispatch
// it answers; PYC_DBG_INCMATCH=1 prints its counters). A receiver widens one
// member at a time, and each widening used to re-match the whole union; the
// delta path below matches only the new members against the entry for the
// previous arguments (found in O(1) by last_by_args) and merges. Exact: 0
// mismatches over the suite and corpus with =2. With the candidate prefilter
// (IFA_PREFILTER) it takes an 80-class deepcopy bench from 161 s to 53 s.
//
// A miss whose arguments EXTEND an existing cache entry E -- every argument
// type a superset of E's, the selector unchanged -- where every new
// CreationSet c has a TWIN t in E's type at the same position (same Sym,
// static arity and member count), is answered from E without matching.
// Every test the matcher applies to a member reads only what twins share:
// pattern_match_sym keys on the Sym, arity_admits on the static arity, and
// candidate selection (find_best_matches, subsumes_arg, set_filters) on
// cs->sym and cs->sym->type. So c lands in exactly the formal filters t
// did, and the result is E's matches with c added wherever t is. Two guards
// keep that exact: E has no nested (pattern) positions, so no member was
// recursed into; and t appears in no other argument, so "the filters t is
// in" names the formals of this argument only.
static int incmatch_mode() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_INCMATCH") ? atoi(getenv("IFA_INCMATCH")) : 1;
  return e;
}
bool incmatch_no_record = false;
enum { IM_TRIED, IM_USED, IM_NO_ENTRY, IM_NESTED, IM_SELECTOR, IM_NOT_SUPERSET, IM_NO_TWIN, IM_TWIN_SHARED,
       IM_CHECKED, IM_MISMATCH, IM_DELTA_USED, IM_DELTA_MULTIPOS, IM_N };
static int pattern_match_full(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                              PNode *visibility_point, Vec<Match *> &matches);
static long incmatch_stat[IM_N];
#include <chrono>
static double incmatch_t[4];  // fast ok, fast failed, full after a failed try, full with no try
static long incmatch_entries_scanned = 0, incmatch_last_by_args = 0;
static int incmatch_last_reason = 0;
static int incmatch_path = 0;  // 1 twin, 2 delta
static double incmatch_reason_t[16];
static long incmatch_reason_w[16];
static double im_now() { return std::chrono::duration<double>(std::chrono::steady_clock::now().time_since_epoch()).count(); }
static void incmatch_report() {
  fprintf(stderr, "INCMATCH-TIME fast_ok=%.2f fast_fail=%.2f full_after_fail=%.2f entries_scanned=%ld last_by_args=%ld\n",
          incmatch_t[0], incmatch_t[1], incmatch_t[2], incmatch_entries_scanned, incmatch_last_by_args);
  static cchar *rn[IM_N] = {"tried", "used", "no_entry", "nested", "selector", "not_superset", "no_twin",
                            "twin_shared", "checked", "MISMATCH", "delta_used", "delta_multipos"};
  for (int i = 0; i < IM_N; i++)
    if (incmatch_reason_t[i] > 0)
      fprintf(stderr, "INCMATCH-FULL reason=%s time=%.2f n=%ld avg_width=%.1f\n", rn[i], incmatch_reason_t[i],
              incmatch_stat[i], incmatch_stat[i] ? (double)incmatch_reason_w[i] / incmatch_stat[i] : 0.0);
  static cchar *names[IM_N] = {"tried", "used", "no_entry", "nested", "selector", "not_superset", "no_twin",
                               "twin_shared", "checked", "MISMATCH", "delta_used", "delta_multipos"};
  fprintf(stderr, "INCMATCH");
  for (int i = 0; i < IM_N; i++) fprintf(stderr, " %s=%ld", names[i], incmatch_stat[i]);
  fprintf(stderr, "\n");
}
static bool cs_twin(CreationSet *a, CreationSet *b) {
  return a->sym == b->sym && a->static_arity == b->static_arity && a->no_static_arity == b->no_static_arity &&
         a->vars.n == b->vars.n;
}
// Returns 1 and fills `matches` (and a new cache entry when `record`) when
// the delta applies; 0 otherwise, with the reason counted.
static int incmatch_try(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                        PNode *visibility_point, Vec<Match *> &matches, bool record) {
  MatchCache *mc = send->match_cache;
  ++incmatch_stat[IM_TRIED];
  if (!mc || !mc->n) return incmatch_last_reason = IM_NO_ENTRY, ++incmatch_stat[IM_NO_ENTRY], 0;
  int reason = IM_NO_ENTRY;
  MatchCacheEntry *delta_e = nullptr;  // a superset entry whose new members lack twins
  // The last entry for this argument tuple, if it is a superset base: then it
  // is the base, found without scanning (the scan was most of this path's
  // cost, 113 M entries on a 60-class deepcopy bench).
  if (MatchCacheEntry *b = mc->last_by_args.get(dispatch_memo_key(args))) {
    bool ok = b->generation == standing_generation && b->is_closure == is_closure && b->partial == partial && b->visibility_point == visibility_point &&
              b->top_out.n == args.n && (b->arity_epoch < 0 || b->arity_epoch == dispatch_arity_epoch) &&
              b->top_out.v[0] == args.v[0]->out;
    form_MPositionAType(x, b->all_args) if (x->key->pos.n != 1) ok = false;
    bool grew = false;
    for (int i = 1; ok && i < args.n; i++) {
      AType *o = b->top_out.v[i], *n = args.v[i]->out;
      if (o == n) continue;
      grew = true;
      for (CreationSet *c : o->sorted) if (c && !n->in(c)) { ok = false; break; }
    }
    if (ok && grew) delta_e = b, ++incmatch_last_by_args;
  }
  if (!delta_e) for (MatchCacheEntry *e : *mc) {
    ++incmatch_entries_scanned;
    if (e->is_closure != is_closure || e->partial != partial || e->visibility_point != visibility_point) continue;
    if (e->top_out.n != args.n) continue;
    if (e->arity_epoch >= 0 && e->arity_epoch != dispatch_arity_epoch) continue;
    bool nested = false;
    form_MPositionAType(x, e->all_args) if (x->key->pos.n != 1) nested = true;
    if (nested) { reason = IM_NESTED; continue; }
    if (e->top_out.v[0] != args.v[0]->out) { if (reason < IM_SELECTOR) reason = IM_SELECTOR; continue; }
    // every argument a superset; collect (new member, twin, position)
    Vec<CreationSet *> news, twins;
    Vec<int> at;
    bool ok = true;
    for (int i = 0; i < args.n && ok; i++) {
      AType *o = e->top_out.v[i], *n = args.v[i]->out;
      if (o == n) continue;
      for (CreationSet *c : o->sorted) if (c && !n->in(c)) { ok = false; break; }
      if (!ok) { if (reason < IM_NOT_SUPERSET) reason = IM_NOT_SUPERSET; break; }
      for (CreationSet *c : n->sorted) {
        if (!c || o->in(c)) continue;
        CreationSet *t = nullptr;
        for (CreationSet *oc : o->sorted) if (oc && cs_twin(oc, c)) { t = oc; break; }
        if (!t) {
          ok = false;
          if (reason < IM_NO_TWIN) reason = IM_NO_TWIN;
          if (!delta_e) {  // still a superset at every position?
            bool sup = true;
            for (int j = 0; j < args.n && sup; j++)
              for (CreationSet *oc : e->top_out.v[j]->sorted) if (oc && !args.v[j]->out->in(oc)) { sup = false; break; }
            if (sup) delta_e = e;
          }
          break;
        }
        news.add(c), twins.add(t), at.add(i);
      }
    }
    if (!ok) continue;
    for (int k = 0; k < news.n && ok; k++)
      for (int j = 0; j < args.n; j++) {
        if (j == at[k]) continue;
        if (e->top_out.v[j]->in(twins[k]) || args.v[j]->out->in(news[k])) { ok = false; break; }
      }
    if (!ok) { if (reason < IM_TWIN_SHARED) reason = IM_TWIN_SHARED; continue; }
    // the delta applies: E's matches, each new member added where its twin is
    for (Match *mm : *e) {
      Match *m = new Match(*mm);
      Vec<MPosition *> keys;
      form_Map(MapMPositionATypeElem, x, m->formal_filters) keys.add(x->key);
      for (MPosition *fp : keys) {
        AType *f = m->formal_filters.get(fp);
        if (!f) continue;
        Vec<CreationSet *> add;
        for (int k = 0; k < news.n; k++) if (f->in(twins[k])) add.set_add(news[k]);
        if (add.n) {  // an explicit set, as cache_copy builds it -- not type_union, which subsumes
          for (CreationSet *c : f->sorted) if (c) add.set_add(c);
          add.set_to_vec();
          m->formal_filters.put(fp, make_AType(add));
        }
      }
      m->visibility_points.set_add(visibility_point);
      matches.add(m);
    }
    incmatch_path = 1;
    for (AVar *a : args) a->arg_of_send.add(send);
    if (record) {
      MatchCacheEntry *ne = new MatchCacheEntry(is_closure, partial, visibility_point);
      ne->arity_epoch = e->arity_epoch;
      form_MPositionAType(x, e->all_args) {
        int i = (int)Position2int(x->key->pos[0]) - 1;
        ne->all_args.put(x->key, i >= 0 && i < args.n ? args.v[i]->out : x->value);
      }
      for (AVar *a : args) ne->top_out.add(a->out);
      for (Match *m : matches) ne->add(intern_cached_match(m));
      mc->insert(ne);
      mc->last_by_args.put(dispatch_memo_key(args), ne);
    }
    return 1;
  }
  incmatch_last_reason = reason;
  if (delta_e) {
    // One grown position: match only (new members there) x (old members
    // elsewhere), then merge with E. Combinations are independent in the
    // matcher (find_best_cs_match picks winners per combination and
    // set_filters adds that combination's members), so the union of the two
    // results is the full result -- the check mode is what says so.
    // Grown positions G. Every new combination has a FIRST grown position
    // holding a new member, so partition by it: run k sets G[<k] to their
    // old types, G[k] to its delta, G[>k] to their full current types.
    Vec<int> G;
    for (int j = 0; j < args.n; j++)
      if (delta_e->top_out.v[j] != args.v[j]->out) G.add(j);
    if (G.n && G[0] > 0) {
      if (G.n > 1) ++incmatch_stat[IM_DELTA_MULTIPOS];
      Vec<AType *> full;
      for (AVar *a : args) full.add(a->out);
      Vec<Match *> dm;
      bool saved = incmatch_no_record;
      incmatch_no_record = true;
      for (int k = 0; k < G.n; k++) {
        Vec<CreationSet *> delta;
        for (CreationSet *c : full.v[G[k]]->sorted) if (c && !delta_e->top_out.v[G[k]]->in(c)) delta.add(c);
        for (int q = 0; q < G.n; q++)
          args.v[G[q]]->out = q < k ? delta_e->top_out.v[G[q]] : q == k ? make_AType(delta) : full.v[G[q]];
        Vec<Match *> part;
        pattern_match_full(args, names, send, is_closure, partial, visibility_point, part);
        dm.append(part);
      }
      for (int q = 0; q < G.n; q++) args.v[G[q]]->out = full.v[G[q]];
      incmatch_no_record = saved;
      // merge E's matches and the delta's, in fun-id order as cannonicalize_matches emits
      Vec<Match *> merged;
      for (Match *mm : *delta_e) merged.add(new Match(*mm));
      for (Match *d : dm) {
        Match *hit = nullptr;
        for (Match *m : merged) if (m->fun == d->fun) { hit = m; break; }
        if (hit) {
          form_Map(MapMPositionATypeElem, x, d->formal_filters) {
            AType *t = hit->formal_filters.get(x->key);
            if (!t) { hit->formal_filters.put(x->key, x->value); continue; }
            Vec<CreationSet *> u;
            for (CreationSet *c : t->sorted) if (c) u.set_add(c);
            for (CreationSet *c : x->value->sorted) if (c) u.set_add(c);
            u.set_to_vec();
            hit->formal_filters.put(x->key, make_AType(u));
          }
          hit->visibility_points.set_union(d->visibility_points);
        } else
          merged.add(new Match(*d));
      }
      std::sort(merged.v, merged.v + merged.n, [](Match *a, Match *b) { return a->fun->id < b->fun->id; });
      for (Match *m : merged) {
        m->visibility_points.set_add(visibility_point);
        matches.add(m);
      }
      for (AVar *a : args) a->arg_of_send.add(send);
      if (record) {
        MatchCacheEntry *ne = new MatchCacheEntry(is_closure, partial, visibility_point);
        ne->arity_epoch = delta_e->arity_epoch;
        form_MPositionAType(x, delta_e->all_args) {
          int i = (int)Position2int(x->key->pos[0]) - 1;
          ne->all_args.put(x->key, i >= 0 && i < args.n ? args.v[i]->out : x->value);
        }
        for (AVar *a : args) ne->top_out.add(a->out);
        for (Match *m : matches) ne->add(intern_cached_match(m));
        mc->insert(ne);
        mc->last_by_args.put(dispatch_memo_key(args), ne);
      }
      ++incmatch_stat[IM_DELTA_USED];
      incmatch_path = 2;
      return 1;
    }
  }
  ++incmatch_stat[reason];
  return 0;
}
static bool incmatch_same(Vec<Match *> &a, Vec<Match *> &b) {
  if (a.n != b.n) return false;
  for (int i = 0; i < a.n; i++) {
    Match *x = a[i], *y = b[i];
    if (x->fun != y->fun || x->is_partial != y->is_partial) return false;
    int nx = 0, ny = 0;
    form_Map(MapMPositionATypeElem, e, x->formal_filters) {
      ++nx;
      if (y->formal_filters.get(e->key) != e->value) return false;
    }
    form_Map(MapMPositionATypeElem, e, y->formal_filters) ++ny;
    if (nx != ny) return false;
  }
  return true;
}

// ifa/207 step 1, CHECK MODE, off by default (IFA_VERDICTKEY=1; =2 also
// recomputes every key instead of reading the memo, to validate the memo).
// Changes nothing the analysis sees. It asks whether a member's routing is a
// function of the member alone, which is what admitting a member through an
// existing edge (dispatch as a standing constraint) relies on.
//
// The key of a member at an actual position, over the candidates the selector
// admits, is computed from exactly what the matcher's tests read of a member:
//   - which candidates accept it: the dispatch tables, arity_admits,
//     is_exact_match and is_this;
//   - for each of those, its promotion and coercion, verify_arg's verdict and
//     reverify_filters';
//   - only where those candidates' formal types differ, what subsumes_arg
//     reads to order them: isa, and the relative place of the types in the
//     member's MRO;
//   - the member's own Sym only when a generic candidate accepts it.
// It deliberately does not read the Sym otherwise. A Sym key cannot compress
// a union of subclasses that all route to one method (othello3).
//
// Two checks, each of which is the stop condition if it fails:
//   - partition: two members with one key at a position are in the same
//     (function, formal) filters of the finished match;
//   - tuple: the winners at a leaf of find_best_matches are a function of the
//     tuple of keys, across dispatches, contours and passes of one send site.
// Sends with named actuals or a pattern formal among their candidates are
// counted and skipped; 207 leaves pattern formals on the current matcher.
struct VerdictKeys {
  std::vector<std::unordered_map<CreationSet *, uint64_t>> keys;
  uint64_t seed = 0;
};
static std::unordered_map<uint64_t, uint64_t> vk_memo;    // (candidates, position, member state) -> key
static std::unordered_map<uint64_t, uint64_t> vk_tuples;  // (site, candidates, key tuple) -> winners
static long vk_dispatches, vk_checked, vk_skip_named, vk_skip_pattern, vk_positions, vk_partition_mismatch, vk_leaves,
    vk_tuple_mismatch, vk_overfine;
struct VkBand {
  long n = 0;
  double width = 0, keys = 0, verdicts = 0, log_keys = 0, log_verdicts = 0;
};
static VkBand vk_band[2];  // the widest position of a dispatch: 32-499, 500+

static std::unordered_map<uint64_t, uint64_t> vkc_memo;  // (candidates, votes, member state) -> collapse key
static void vk_clear() {
  vkc_memo.clear();
  vk_memo.clear();
  vk_tuples.clear();
}
static int vk_mode() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_VERDICTKEY") ? atoi(getenv("IFA_VERDICTKEY")) : 0;
  return e;
}
static inline uint64_t vk_mix(uint64_t h, uint64_t v) {
  h ^= (v + 1) * 0x9E3779B97F4A7C15ull;
  h = (h << 27) | (h >> 37);
  return h * 0xFF51AFD7ED558CCDull;
}
static cchar *vk_name(Sym *s) { return s && s->name ? s->name : "?"; }
static void vk_report() {
  fprintf(stderr,
          "VERDICTKEY dispatches=%ld checked=%ld skip_named=%ld skip_pattern=%ld positions=%ld PARTITION_MISMATCH=%ld "
          "leaves=%ld tuples=%zu TUPLE_MISMATCH=%ld overfine_positions=%ld\n",
          vk_dispatches, vk_checked, vk_skip_named, vk_skip_pattern, vk_positions, vk_partition_mismatch, vk_leaves,
          vk_tuples.size(), vk_tuple_mismatch, vk_overfine);
  static cchar *bands[2] = {"32-499", "500+"};
  for (int i = 0; i < 2; i++) {
    VkBand &b = vk_band[i];
    if (!b.n) continue;
    fprintf(stderr, "VERDICTKEY-WIDE band=%s n=%ld width=%.1f keys=%.1f verdicts=%.1f geo_keys=%.1f geo_verdicts=%.1f\n",
            bands[i], b.n, b.width / b.n, b.keys / b.n, b.verdicts / b.n, pow(2.0, b.log_keys / b.n),
            pow(2.0, b.log_verdicts / b.n));
  }
}

// The candidates at `acpp` that accept `cs`, as find_arg_matches asks.
static void vk_accepted(Matcher &m, AVar *a, CreationSet *cs, MPosition *acpp, Vec<Fun *> *candidates, Vec<Fun *> &funs) {
  Sym *sym = cs->sym, *aspect = a->var->sym->aspect;
  if (aspect) {
    if (!aspect->specializers.set_in(cs->sym) && (cs->sym != sym_nil_type || !sym_object->specializers.set_in(aspect)))
      return;
    sym = aspect;
  }
  m.pattern_match_sym(sym, acpp, candidates, funs, 0);
}

static uint64_t vk_digest(Vec<Fun *> *candidates, Vec<Fun *> &function_values) {
  uint64_t sum = candidates ? 1 : 2;
  if (candidates)
    for (Fun *f : *candidates) if (f) sum += vk_mix(11, f->id);
  for (Fun *f : function_values) if (f) sum += vk_mix(13, f->id);
  return sum;
}

// What the matcher's leaf reads of member `cs` at one actual position, over
// candidates that accept it there (`formals[k]` is `funs[k]`'s formal at that
// position, or null for a varargs candidate past its formals).
static uint64_t vk_core(AVar *a, CreationSet *cs, Fun **funs, Sym **formals, int n) {
  Sym *aspect = a->var->sym->aspect;
  uint64_t h = 17;
  std::vector<Sym *> types;
  bool generic = false;
  for (int k = 0; k < n; k++) {
    Fun *f = funs[k];
    Sym *formal = formals[k];
    if (!formal) {  // a varargs candidate past its formals takes every member
      h = vk_mix(h, f->id);
      continue;
    }
    if (!arity_admits(formal, cs)) continue;
    Sym *declared = dispatch_type(formal);
    if (formal->is_exact_match && cs->sym != declared && cs->sym->type != declared &&
        cs->sym->type->meta_type != declared)
      continue;
    if (formal->is_this && cs->sym == sym_nil_type) continue;
    // promotion_uses, then coercion_uses, then verify_arg
    Sym *concrete = (aspect ? aspect : cs->sym)->type, *ft = declared, *promoted = nullptr;
    bool coerced = false;
    if (ft != concrete) {
      Sym *p = if1->callback->promote(f, formal, ft, concrete);
      if (p && p != concrete) promoted = ft = p;
    }
    if (ft != concrete) {
      Sym *c = if1->callback->coerce(concrete, ft);
      if (c && c != concrete) coerced = true, ft = c;
    }
    bool nil_aspect = cs->sym == sym_nil_type && aspect && sym_object->specializers.set_in(aspect);
    if (!promoted && !coerced) {
      Sym *actual = nil_aspect ? aspect : cs->sym;
      if (ft != actual && !ft->specializers.set_in(actual->type)) continue;
    }
    // reverify_filters' `keeps`
    bool keeps = false;
    if (nil_aspect)
      keeps = declared->specializers.set_in(aspect);
    else {
      keeps = declared == cs->sym || declared->specializers.set_in(cs->sym->type);
      if (!keeps) for (Sym *s : declared->dispatch_types) if (s->specializers.set_in(cs->sym->type)) { keeps = true; break; }
    }
    h = vk_mix(h, f->id);
    h = vk_mix(h, promoted ? promoted->id : 0);
    h = vk_mix(h, (coerced ? 2 : 0) | (keeps ? 1 : 0));
    if (f->is_generic) generic = true;
    if (std::find(types.begin(), types.end(), ft->type) == types.end()) types.push_back(ft->type);
  }
  if (types.size() > 1) {  // subsumes_arg compares these only when they differ
    std::sort(types.begin(), types.end(), [](Sym *x, Sym *y) { return x->id < y->id; });
    std::vector<int> places;
    for (Sym *t : types) {
      int at = cs->sym->dispatch_types.index(t);
      if (at >= 0) places.push_back(at);
    }
    std::sort(places.begin(), places.end());
    for (Sym *t : types) {
      int at = cs->sym->dispatch_types.index(t), rank = -1;
      if (at >= 0) rank = std::lower_bound(places.begin(), places.end(), at) - places.begin();
      h = vk_mix(h, t->id);
      h = vk_mix(h, (t->isa.set_in(cs->sym) ? 1 : 0) | (t->isa.set_in(cs->sym->type) ? 2 : 0));
      h = vk_mix(h, (uint64_t)(int64_t)rank);
    }
  }
  if (generic) h = vk_mix(h, cs->sym->id);
  return h;
}

// IFA_VKCOLLAPSE=0 turns the verdict-key collapse off; =2 runs the matcher
// again without it on every full match and compares the two results.
static int vkcollapse_force = -1;
static int vkcollapse_mode() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_VKCOLLAPSE") ? atoi(getenv("IFA_VKCOLLAPSE")) : 1;
  return vkcollapse_force >= 0 ? vkcollapse_force : e;
}
// The key find_best_matches groups an argument's members by. `digest` names
// the live candidates and their formals at the position, `votes` which of
// them cover `cs`, and funs/formals are those. The key is a function of
// (digest, votes) and of what vk_core reads of the member: its Sym, the
// actual's aspect and its arity.
static uint64_t vk_collapse_key(AVar *a, CreationSet *cs, uint64_t digest, uint64_t votes, Fun **funs, Sym **formals,
                                int n) {
  Sym *aspect = a->var->sym->aspect;
  uint64_t mk = vk_mix(vk_mix(digest, votes), cs->sym->id);
  mk = vk_mix(mk, aspect ? aspect->id : 0);
  mk = vk_mix(mk, cs->no_static_arity);
  mk = vk_mix(mk, (uint64_t)(int64_t)cs->static_arity);
  auto it = vkc_memo.find(mk);
  if (it != vkc_memo.end()) return it->second;
  uint64_t h = vk_core(a, cs, funs, formals, n);
  vkc_memo.emplace(mk, h);
  return h;
}

static uint64_t vk_member_key(Matcher &m, AVar *a, CreationSet *cs, MPosition *acpp, Vec<Fun *> *candidates,
                              uint64_t digest) {
  Sym *aspect = a->var->sym->aspect;
  uint64_t mk = vk_mix(digest, (uintptr_t)acpp);
  mk = vk_mix(mk, cs->sym->id);
  mk = vk_mix(mk, aspect ? aspect->id : 0);
  mk = vk_mix(mk, cs->no_static_arity);
  mk = vk_mix(mk, (uint64_t)(int64_t)cs->static_arity);
  if (vk_mode() != 2) {
    auto it = vk_memo.find(mk);
    if (it != vk_memo.end()) return it->second;
  }
  Vec<Fun *> funs;
  vk_accepted(m, a, cs, acpp, candidates, funs);
  std::vector<Fun *> accepted;
  for (Fun *f : funs) if (f) accepted.push_back(f);
  std::sort(accepted.begin(), accepted.end(), [](Fun *x, Fun *y) { return x->id < y->id; });
  std::vector<Sym *> formals;
  for (Fun *f : accepted) formals.push_back(f->arg_syms.get(acpp));
  uint64_t h = vk_core(a, cs, accepted.data(), formals.data(), (int)accepted.size());
  if (vk_mode() != 2) vk_memo.emplace(mk, h);
  return h;
}

// Compute every member's key for this dispatch. Returns false for a send the
// check does not cover.
static bool vk_begin(Matcher &m, VerdictKeys &vk, Vec<AVar *> &args, Vec<cchar *> &names, Vec<Fun *> *visible) {
  static bool registered = false;
  if (!registered) registered = true, atexit(vk_report);
  ++vk_dispatches;
  for (int i = 0; i < names.n; i++)
    if (names[i]) return ++vk_skip_named, false;
  std::vector<MPosition *> positions;
  MPosition app;
  app.push(1);
  for (int i = 0; i < args.n; i++, app.inc()) positions.push_back(cannonicalize_mposition(app));
  // The candidates the selector admits: what find_arg_matches leaves in
  // partial_matches after position 0.
  Vec<Fun *> selected;
  for (CreationSet *cs : args[0]->out->sorted) vk_accepted(m, args[0], cs, positions[0], visible, selected);
  for (Fun *f : selected) if (f)
    for (int i = 0; i < args.n; i++) {
      Sym *formal = f->arg_syms.get(positions[i]);
      if (formal && formal->is_pattern) return ++vk_skip_pattern, false;
    }
  uint64_t d0 = vk_digest(visible, m.function_values), d1 = vk_digest(&selected, m.function_values);
  vk.keys.resize(args.n);
  for (int i = 0; i < args.n; i++)
    for (CreationSet *cs : args[i]->out->sorted)
      vk.keys[i][cs] = vk_member_key(m, args[i], cs, positions[i], i ? &selected : visible, i ? d1 : d0);
  vk.seed = vk_mix(vk_mix(vk_mix(d0, d1), m.send->var->id), (m.is_closure ? 8 : 0) | (uint64_t)m.partial);
  m.vk = &vk;
  ++vk_checked;
  return true;
}

static void vk_leaf(Matcher &m, Vec<CreationSet *> &csargs, Vec<Fun *> &winners) {
  VerdictKeys &vk = *m.vk;
  uint64_t tuple = vk.seed, won = 0;
  for (int i = 0; i < csargs.n; i++) tuple = vk_mix(tuple, vk.keys[i][csargs[i]]);
  for (Fun *f : winners) if (f) won += vk_mix(19, f->id);
  ++vk_leaves;
  auto r = vk_tuples.emplace(tuple, won);
  if (!r.second && r.first->second != won && ++vk_tuple_mismatch <= 20) {
    fprintf(stderr, "VERDICTKEY TUPLE send=%d line=%d args:", m.send->id, m.send->var->sym->source_line());
    for (CreationSet *cs : csargs) fprintf(stderr, " %s#%d", vk_name(cs->sym), cs->id);
    fprintf(stderr, " winners:");
    for (Fun *f : winners) if (f) fprintf(stderr, " %s#%d", vk_name(f->sym), f->id);
    fprintf(stderr, "\n");
  }
}

static void vk_check(Matcher &m, VerdictKeys &vk, Vec<AVar *> &args, Vec<Match *> &matches) {
  std::vector<std::unordered_map<CreationSet *, uint64_t>> verdict(args.n);
  for (Match *mm : matches) {
    PMatch *pm = m.match_map.get(mm->fun);
    form_MPositionAType(x, mm->formal_filters) {
      if (!x->value || x->key->pos.n != 1) continue;
      MPosition *acp = pm ? to_actual(x->key, pm) : x->key;
      if (!acp->last_is_positional()) continue;
      int i = (int)Position2int(acp->last()) - 1;
      if (i < 0 || i >= args.n) continue;
      uint64_t route = vk_mix(vk_mix(23, mm->fun->id), Position2int(x->key->last()));
      for (CreationSet *cs : x->value->sorted) if (cs) verdict[i][cs] += route;
    }
  }
  int widest_w = -1;
  size_t widest_k = 0, widest_v = 0;
  for (int i = 0; i < args.n; i++) {
    ++vk_positions;
    std::unordered_map<uint64_t, std::pair<uint64_t, CreationSet *>> by_key;
    std::unordered_map<uint64_t, int> verdicts;
    for (CreationSet *cs : args[i]->out->sorted) {
      auto f = verdict[i].find(cs);
      uint64_t v = f == verdict[i].end() ? 0 : f->second;
      verdicts[v] = 1;
      auto r = by_key.emplace(vk.keys[i][cs], std::make_pair(v, cs));
      if (!r.second && r.first->second.first != v && ++vk_partition_mismatch <= 20) {
        CreationSet *o = r.first->second.second;
        fprintf(stderr, "VERDICTKEY PARTITION send=%d line=%d position=%d: %s#%d and %s#%d share a key; matches:", m.send->id,
                m.send->var->sym->source_line(), i, vk_name(cs->sym), cs->id, vk_name(o->sym), o->id);
        for (Match *mm : matches) fprintf(stderr, " %s#%d", vk_name(mm->fun->sym), mm->fun->id);
        fprintf(stderr, "\n");
      }
    }
    if (by_key.size() > verdicts.size()) ++vk_overfine;
    if (args[i]->out->sorted.n > widest_w) {
      widest_w = args[i]->out->sorted.n;
      widest_k = by_key.size(), widest_v = verdicts.size();
    }
  }
  if (widest_w >= 32) {
    VkBand &b = vk_band[widest_w < 500 ? 0 : 1];
    ++b.n;
    b.width += widest_w;
    b.keys += widest_k;
    b.verdicts += widest_v;
    b.log_keys += log2((double)widest_k);
    b.log_verdicts += log2((double)widest_v);
  }
}

// ifa/207 step 2: dispatch as a standing constraint, off by default.
// IFA_STANDING=1 uses it; =2 keeps today's dispatch and checks every answer
// it would have given against the matcher's.
//
// After a real dispatch a send remembers, per actual position, the verdict
// key of every member present and which (function, formal) filters each key
// reaches. When the send fires again and every new member's key is already
// known, no new tuple of keys exists (step 1: a leaf's winners are a function
// of the tuple, and the keys seen are the product enumerated by the last
// dispatch). So the matcher has nothing to decide: each new member goes into
// exactly the filters its key already reaches. The result is built as the
// Match the matcher would have returned and goes to the same make_AEdges.
//
// A new key, any growth of the selector position, or a change of the arity
// epoch falls back to the real dispatch. The state lives for one flow run
// (standing_generation) because a run re-derives its types from bottom.
int standing_generation = 0;
int standing_mode() {
  static int e = -1;
  if (e < 0) e = getenv("IFA_STANDING") ? atoi(getenv("IFA_STANDING")) : 1;
  return e;
}
class StandingRoute : public gc {
 public:
  Fun *fun;
  MPosition *formal;
  AType *filter;
  Vec<CreationSet *> pending;
};
typedef Map<void *, Vec<StandingRoute *> *> StandingRoutes;
typedef MapElem<Fun *, Vec<StandingRoute *> *> StandingFunElem;
class StandingDispatch : public gc {
 public:
  int generation, arity_epoch, is_closure;
  Partial_kind partial;
  PNode *visibility_point;
  bool all_visible;
  uint64_t d0, d1;
  Vec<AVar *> args;
  Vec<AType *> seen;
  Vec<MPosition *> positions;
  Vec<Fun *> visible, selected, function_values;
  Vec<StandingRoutes *> routes;
  Map<Fun *, Vec<StandingRoute *> *> by_fun;
  Vec<StandingRoute *> all_routes;
};
static long st_fires, st_used, st_used_empty, st_no_state, st_stale, st_new_key, st_selector, st_shrunk, st_recorded,
    st_refused, st_unused, st_checked, st_mismatch;
static void standing_report() {
  fprintf(stderr,
          "STANDING fires=%ld used=%ld used_no_delta=%ld no_state=%ld stale=%ld new_key=%ld selector=%ld shrunk=%ld "
          "recorded=%ld refused=%ld unused=%ld checked=%ld MISMATCH=%ld\n",
          st_fires, st_used, st_used_empty, st_no_state, st_stale, st_new_key, st_selector, st_shrunk, st_recorded,
          st_refused, st_unused, st_checked, st_mismatch);
}
static void standing_register() {
  static bool registered = false;
  // The counters print in check mode, or when asked for (IFA_DBG_STANDING).
  if (standing_mode() != 2 && !getenv("IFA_DBG_STANDING")) registered = true;
  if (!registered) registered = true, atexit(standing_report);
}
static inline void *st_key(uint64_t k) { return (void *)(uintptr_t)(k | 1); }

static uint64_t st_member_key(Matcher &m, StandingDispatch *st, int i, CreationSet *cs) {
  return vk_member_key(m, st->args[i], cs, st->positions[i], i ? &st->selected : (st->all_visible ? nullptr : &st->visible),
                       i ? st->d1 : st->d0);
}

// Remember what this real dispatch decided, or drop the state if the send
// is one the standing path does not cover.
void standing_record(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                     PNode *visibility_point, Vec<Match *> &matches) {
  standing_register();
  MatchCache *mc = send->match_cache;
  if (mc) mc->standing = nullptr;
  bool covered = matches.n && !is_closure && partial != Partial_ALWAYS && args[0]->out->n == 1;
  for (int i = 0; covered && i < names.n; i++) if (names[i]) covered = false;
  for (Match *mm : matches) if (mm->is_partial) covered = false;
  if (!covered) return (void)++st_refused;
  if (!mc) mc = send->match_cache = new MatchCache;
  if (mc->standing_records >= 8 && mc->standing_uses * 8 < mc->standing_records) return (void)++st_unused;
  mc->standing_records++;
  StandingDispatch *st = new StandingDispatch;
  st->generation = standing_generation;
  st->arity_epoch = dispatch_arity_epoch;
  st->is_closure = is_closure;
  st->partial = partial;
  st->visibility_point = visibility_point;
  st->args.copy(args);
  Matcher m(send, args[0], is_closure, partial);
  Vec<Fun *> *visible = nullptr;
  find_visible_functions(args, visibility_point, &visible, m.function_values);
  st->all_visible = !visible;
  if (visible) st->visible.copy(*visible);
  st->function_values.copy(m.function_values);
  MPosition app;
  app.push(1);
  for (int i = 0; i < args.n; i++, app.inc()) st->positions.add(cannonicalize_mposition(app));
  for (CreationSet *cs : args[0]->out->sorted)
    vk_accepted(m, args[0], cs, st->positions[0], visible, st->selected);
  for (Fun *f : st->selected) if (f)
    for (int i = 0; i < args.n; i++) {
      Sym *formal = f->arg_syms.get(st->positions[i]);
      if (formal && formal->is_pattern) return (void)++st_refused;
    }
  st->d0 = vk_digest(visible, m.function_values);
  st->d1 = vk_digest(&st->selected, m.function_values);
  for (int i = 0; i < args.n; i++) {
    st->seen.add(args[i]->out);
    StandingRoutes *r = new StandingRoutes;
    st->routes.add(r);
    for (CreationSet *cs : args[i]->out->sorted) {
      void *k = st_key(st_member_key(m, st, i, cs));
      if (!r->get(k)) r->put(k, new Vec<StandingRoute *>);
    }
  }
  for (Match *mm : matches) {
    Vec<StandingRoute *> *rs = new Vec<StandingRoute *>;
    st->by_fun.put(mm->fun, rs);
    form_MPositionAType(x, mm->formal_filters) {
      if (!x->value || x->key->pos.n != 1 || !x->key->last_is_positional()) continue;
      int i = (int)Position2int(x->key->last()) - 1;
      if (i < 0 || i >= args.n) continue;
      StandingRoute *r = new StandingRoute;
      r->fun = mm->fun;
      r->formal = x->key;
      r->filter = x->value;
      rs->add(r);
      st->all_routes.add(r);
      for (CreationSet *cs : x->value->sorted) if (cs) {
        Vec<StandingRoute *> *v = st->routes[i]->get(st_key(st_member_key(m, st, i, cs)));
        if (v && (!v->n || v->v[v->n - 1] != r)) v->add(r);
      }
    }
  }
  mc->standing = st;
  ++st_recorded;
}

// Answer a firing without matching, if no new key arrived. Returns 1 and
// fills `admitted` with the Match of every function a new member reaches
// (none, if nothing new arrived). With `check`, the prediction is compared
// with the matcher's answer instead.
int standing_try(Vec<AVar *> &args, AVar *send, int is_closure, Partial_kind partial, PNode *visibility_point,
                 Vec<Match *> &admitted, Vec<Match *> *check) {
  standing_register();
  ++st_fires;
  StandingDispatch *st = send->match_cache ? send->match_cache->standing : nullptr;
  if (!st) return ++st_no_state, 0;
  if (st->generation != standing_generation || st->arity_epoch != dispatch_arity_epoch || st->is_closure != is_closure ||
      st->partial != partial || st->visibility_point != visibility_point || st->args.n != args.n)
    return ++st_stale, 0;
  for (int i = 0; i < args.n; i++) if (st->args[i] != args[i]) return ++st_stale, 0;
  if (args[0]->out != st->seen[0]) return ++st_selector, 0;
  Matcher m(send, args[0], is_closure, partial);
  m.function_values.copy(st->function_values);
  bool any = false, unknown = false;
  // An argument's type is not monotone in its members: when an abstract type
  // arrives, type_union subsumes the constants it covers. A member that left
  // is a change the routes cannot express, so the matcher answers. Only
  // growth is standing.
  for (int i = 1; i < args.n; i++) {
    if (args[i]->out == st->seen[i]) continue;
    for (CreationSet *cs : st->seen[i]->sorted)
      if (cs && !args[i]->out->set_in(cs)) return ++st_shrunk, 0;
  }
  for (int i = 1; i < args.n && !unknown; i++) {
    if (args[i]->out == st->seen[i]) continue;
    for (CreationSet *cs : args[i]->out->sorted) {
      if (!cs || st->seen[i]->set_in(cs)) continue;
      Vec<StandingRoute *> *v = st->routes[i]->get(st_key(st_member_key(m, st, i, cs)));
      if (!v) { unknown = true; break; }
      any = true;
      for (StandingRoute *r : *v) r->pending.add(cs);
    }
  }
  if (unknown) {
    for (StandingRoute *r : st->all_routes) r->pending.clear();
    return ++st_new_key, 0;
  }
  Vec<Fun *> touched;
  for (StandingRoute *r : st->all_routes) if (r->pending.n) {
    Vec<CreationSet *> u;
    for (CreationSet *c : r->filter->sorted) if (c) u.set_add(c);
    for (CreationSet *c : r->pending) u.set_add(c);
    u.set_to_vec();
    r->filter = make_AType(u);  // an explicit set, as cache_copy builds it
    r->pending.clear();
    touched.set_add(r->fun);
  }
  for (int i = 1; i < args.n; i++) st->seen[i] = args[i]->out;
  if (check) {
    ++st_checked;
    bool same = true;
    int nfuns = 0;
    form_Map(StandingFunElem, x, st->by_fun) if (x->key) ++nfuns;
    if (nfuns != check->n) same = false;
    for (Match *mm : *check) {
      Vec<StandingRoute *> *rs = st->by_fun.get(mm->fun);
      if (!rs) { same = false; break; }
      for (StandingRoute *r : *rs)
        if (mm->formal_filters.get(r->formal) != r->filter) same = false;
    }
    if (!same && ++st_mismatch <= 20) {
      fprintf(stderr, "STANDING MISMATCH send=%d line=%d widths:", send->id, send->var->sym->source_line());
      for (AVar *a : args) fprintf(stderr, " %d", a->out->sorted.n);
      fprintf(stderr, " matcher:");
      for (Match *mm : *check) fprintf(stderr, " %s#%d", vk_name(mm->fun->sym), mm->fun->id);
      fprintf(stderr, "\n");
      for (Match *mm : *check) {
        Vec<StandingRoute *> *rs = st->by_fun.get(mm->fun);
        if (!rs) continue;
        for (StandingRoute *r : *rs) {
          AType *real = mm->formal_filters.get(r->formal);
          if (real == r->filter) continue;
          fprintf(stderr, "   fun#%d formal=%ld predicted:", mm->fun->id, (long)Position2int(r->formal->last()));
          for (CreationSet *c : r->filter->sorted) fprintf(stderr, " %s#%d", vk_name(c->sym), c->id);
          fprintf(stderr, " | matcher:");
          if (real) for (CreationSet *c : real->sorted) fprintf(stderr, " %s#%d", vk_name(c->sym), c->id);
          fprintf(stderr, "\n");
        }
      }
    }
    return 1;
  }
  touched.set_to_vec();
  std::sort(touched.v, touched.v + touched.n, [](Fun *a, Fun *b) { return a->id < b->id; });
  for (Fun *f : touched) {
    Match *mm = new Match(f);
    for (StandingRoute *r : *st->by_fun.get(f)) mm->formal_filters.put(r->formal, r->filter);
    mm->visibility_points.set_add(visibility_point);
    admitted.add(mm);
  }
  ++st_used;
  send->match_cache->standing_uses++;
  if (!any) ++st_used_empty;
  return 1;
}

//
// main dispatch entry point - given a vector of arguments return a vector of
// matches
//
int pattern_match(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                  PNode *visibility_point, Vec<Match *> &matches) {
  pattern_matches++;
  if (incomplete_call(args, send)) return 0;
  pattern_match_complete++;
  if (match_cache_hit(args, send, is_closure, partial, visibility_point, matches)) {
    pattern_match_hits++;
    return matches.n;
  }
  // issues/189: a `*t` call's match depends on the tuple's arity, which a
  // member's twin need not share; it is always matched in full.
  int mode = star_actual_at(args, names) ? 0 : incmatch_mode();
  if (mode) {
    static bool reg = false;
    if (!reg) {
      reg = true;
      if (mode == 2 || getenv("PYC_DBG_INCMATCH")) atexit(incmatch_report);
    }
    if (mode == 1) {
      double t0 = im_now();
      if (incmatch_try(args, names, send, is_closure, partial, visibility_point, matches, true)) {
        ++incmatch_stat[IM_USED];
        incmatch_t[0] += im_now() - t0;
        return matches.n;
      }
      double t1 = im_now();
      incmatch_t[1] += t1 - t0;
      int r = pattern_match_full(args, names, send, is_closure, partial, visibility_point, matches);
      double dt = im_now() - t1;
      incmatch_t[2] += dt;
      incmatch_reason_t[incmatch_last_reason] += dt;
      long w = 0;
      for (AVar *a : args) w += a->out->sorted.n;
      incmatch_reason_w[incmatch_last_reason] += w;
      return r;
    } else {
      Vec<Match *> fast;
      if (incmatch_try(args, names, send, is_closure, partial, visibility_point, fast, false)) {
        int r = pattern_match_full(args, names, send, is_closure, partial, visibility_point, matches);
        ++incmatch_stat[IM_CHECKED];
        if (!incmatch_same(fast, matches)) {
          if (++incmatch_stat[IM_MISMATCH] <= 10) {
            fprintf(stderr, "INCMATCH MISMATCH send=%d fast=%d full=%d:", send->id, fast.n, matches.n);
            for (Match *m : fast) fprintf(stderr, " f:%s", m->fun->sym->name ? m->fun->sym->name : "?");
            for (Match *m : matches) fprintf(stderr, " F:%s", m->fun->sym->name ? m->fun->sym->name : "?");
            fprintf(stderr, " path=%d args:", incmatch_path);
            for (AVar *a : args) fprintf(stderr, " %d", a->out->sorted.n);
            fprintf(stderr, "\n");
            for (int i = 0; i < fast.n && i < matches.n; i++) {
              form_Map(MapMPositionATypeElem, e, matches[i]->formal_filters) {
                AType *fv = fast[i]->formal_filters.get(e->key);
                if (fv == e->value) continue;
                fprintf(stderr, "   formal pos.n=%d last=%ld full:", e->key->pos.n, (long)Position2int(e->key->pos[e->key->pos.n - 1]));
                for (CreationSet *c : e->value->sorted) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
                fprintf(stderr, " | fast:");
                if (fv) for (CreationSet *c : fv->sorted) fprintf(stderr, " %s#%d", c->sym->name ? c->sym->name : "?", c->id);
                else fprintf(stderr, " (none)");
                fprintf(stderr, "\n");
              }
              form_Map(MapMPositionATypeElem, e, fast[i]->formal_filters) if (!matches[i]->formal_filters.get(e->key))
                fprintf(stderr, "   formal only in fast pos.n=%d\n", e->key->pos.n);
            }
          }
        }
        return r;
      }
    }
  }
  return pattern_match_full(args, names, send, is_closure, partial, visibility_point, matches);
}

static int pattern_match_full_(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                               PNode *visibility_point, Vec<Match *> &matches);
static int pattern_match_full(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                              PNode *visibility_point, Vec<Match *> &matches) {
  int r = pattern_match_full_(args, names, send, is_closure, partial, visibility_point, matches);
  // issues/189: a `**d` that found no callee. A `**kw` formal is the only
  // thing it binds, so a callee with named parameters filtered it out
  // before Matcher::build could say why.
  if (!r && send && send->var && !unpacking_refusal_at(send->var->def))
    for (int i = 0; i < args.n; i++) {
      AVar *a = args[i];
      if (!a || !a->var || !a->var->sym || !a->var->sym->is_rest || (i < names.n && names[i]) || !a->out) continue;
      bool dict = false;
      for (CreationSet *cs : a->out->sorted)
        if (cs && !sym_tuple->specializers.set_in(cs->sym->type)) dict = true;
      if (dict)
        refuse_unpacking(send, "'**' unpacking binds only a '**kw' parameter; into named parameters (a "
                         "forwarding decorator's `fn(*a, **kw)`, or `f(**d)`) it is not supported (issues/189)");
    }
  if (prefilter_mode() == 2) {
    static long checked = 0, mismatch = 0;
    static bool reg = false;
    if (!reg) reg = true, atexit([] { fprintf(stderr, "PREFILTER used=%ld checked=%ld MISMATCH=%ld | declined: args<2=%ld fnvalues=%ld star=%ld aspect=%ld wide=%ld\n", prefilter_used, checked, mismatch, prefilter_why[0], prefilter_why[1], prefilter_why[2], prefilter_why[3], prefilter_why[4]); });
    Vec<Match *> chk;
    bool saved = incmatch_no_record;
    incmatch_no_record = true;
    prefilter_force = 0;
    int r2 = pattern_match_full_(args, names, send, is_closure, partial, visibility_point, chk);
    prefilter_force = -1;
    incmatch_no_record = saved;
    checked++;
    if ((r2 != r || !incmatch_same(matches, chk)) && ++mismatch <= 10)
      fprintf(stderr, "PREFILTER MISMATCH send=%d line=%d with=%d without=%d\n", send->id, send->var->sym->source_line(),
              matches.n, chk.n);
  }
  if (vkcollapse_mode() == 2) {
    static long checked = 0, mismatch = 0;
    static bool reg = false;
    if (!reg) reg = true, atexit([] { fprintf(stderr, "VKCOLLAPSE checked=%ld MISMATCH=%ld\n", checked, mismatch); });
    Vec<Match *> chk;
    bool saved = incmatch_no_record;
    incmatch_no_record = true;
    vkcollapse_force = 0;
    pattern_match_full_(args, names, send, is_closure, partial, visibility_point, chk);
    vkcollapse_force = -1;
    incmatch_no_record = saved;
    checked++;
    if (!incmatch_same(matches, chk) && ++mismatch <= 10)
      fprintf(stderr, "VKCOLLAPSE MISMATCH send=%d line=%d new=%d old=%d\n", send->id, send->var->sym->source_line(),
              matches.n, chk.n);
  }
  return r;
}
static int pattern_match_full_(Vec<AVar *> &args, Vec<cchar *> &names, AVar *send, int is_closure, Partial_kind partial,
                               PNode *visibility_point, Vec<Match *> &matches) {
  Matcher matcher(send, args[0], is_closure, partial);
  matcher.visibility_point_ = visibility_point;
  match_star_at = star_actual_at(args, names);
  struct ClearStar { ~ClearStar() { match_star_at = 0; } } clear_star;
  Vec<Fun *> *partial_matches = 0;
  find_visible_functions(args, visibility_point, &partial_matches, matcher.function_values);
  log_dispatch_pattern_match(partial_matches, matcher.function_values, send);
  VerdictKeys verdict_keys;
  Vec<Fun *> vk_visible;
  bool vk_all_visible = !partial_matches;
  if (vk_mode() && partial_matches) vk_visible.copy(*partial_matches);
  MPosition app;
  matcher.top_names = &names;
  matcher.find_all_matches(0, args, names, &partial_matches, app, 0);
  // issues/103: a candidate with no formal of a given actual's NAME is
  // not a match. Without this the named actual keeps its positional slot
  // and is bound through the identity position map -- so
  // `f([1,2], nosuchkw=99)` against `def f(A, B=None, C=None)` resolves
  // with nactuals=3, an empty actual->formal map and one defaulted
  // formal, and `default_wrapper` duly assigns 99 to B. CPython raises
  // TypeError instead.
  //
  // Done HERE, at the top-level entry point, rather than inside
  // find_all_matches: the named path there already rejects correctly (by
  // the time the named actual is processed the candidate list is
  // measured empty), so the surviving match comes from the positional
  // route, and this is where both the candidate list and `names` are in
  // scope.
  //
  // ON by default from 2026-08-16. Corpus, 77 programs: ZERO exit-code
  // changes, and only `life` changes at all (violations 30 -> 35, ess
  // 135 -> 117, css 708 -> 688) -- so the generated code for the other 76
  // is identical and their runtime behaviour cannot have moved. Suite
  // unchanged. PYC_KWSTRICT=0 restores the old silent misbinding.
  //
  // Note what this does and does not buy. It replaces a silent wrong
  // binding with a diagnostic at the call site, which is the important
  // part. It does NOT yet produce CPython's message ("f() got an
  // unexpected keyword argument 'nosuchkw'"): the call simply has no
  // match, so the report is the generic "illegal call argument type",
  // and cg.cc:2055 still emits a runtime abort stub rather than failing
  // the build (ifa/issues/102). Improving both is follow-up work in
  // issues/103.
  if (getenv("PYC_KWSTRICT") ? atoi(getenv("PYC_KWSTRICT")) : 1) if (partial_matches && partial_matches->n) {
    Vec<Fun *> keep;
    Fun *rejected = nullptr;
    cchar *bad = nullptr;
    for (Fun *f : *partial_matches) if (f) {
      bool ok = true;
      // A `**kw` formal takes the keywords no formal is named for.
      for (int i = 0; i < names.n && !f->kw_pos; i++) {
        if (!names[i]) continue;
        MPosition fnp;
        fnp.push(names[i]);
        if (!f->named_to_positional.get(cannonicalize_mposition(fnp))) {
          if (getenv("PYC_DBG_BADKW"))
            fprintf(stderr, "[kwstrict] reject %s: no formal named '%s'\n",
                    f->sym && f->sym->name ? f->sym->name : "?", names[i]);
          if (!rejected) { rejected = f; bad = names[i]; }
          ok = false;
          break;
        }
      }
      if (ok) keep.add(f);
    }
    // Every candidate rejected for a keyword: remember it, so the
    // violation this call becomes can name the keyword (issues/103).
    if (!keep.n && rejected && send && send->var && send->var->def) {
      UnexpectedKeyword *u = new UnexpectedKeyword;
      u->fun_name = rejected->sym && rejected->sym->name ? rejected->sym->name : "?";
      u->keyword = bad;
      unexpected_keywords.put(send->var->def, u);
    }
    partial_matches->move(keep);
  }
  if (!partial_matches || !partial_matches->n) return 0;
  {
    MPosition app;
    Vec<CreationSet *> csargs;
    Vec<Vec<CreationSet *> *> csclasses;
    Vec<Fun *> result;
    matcher.prune_uncoverable(args, app, *partial_matches);
    if (vk_mode()) vk_begin(matcher, verdict_keys, args, names, vk_all_visible ? nullptr : &vk_visible);
    matcher.find_best_matches(args, csargs, *partial_matches, app, result, 1, csclasses);
    // othello3: this ran at every top-level leaf, and rescanned every
    // CreationSet a candidate's formal_sets had accumulated over all the
    // leaves so far -- a candidate covering n receivers was rescanned n
    // times, O(n^2) a dispatch. Its verdict depends only on the FINAL sets
    // (whether a CS is kept is a function of the CS and the formal, not of
    // the leaf that added it), and a candidate kept by some leaf is exactly
    // one whose final sets keep a CS at every position. So once is the same.
    result.set_to_vec();
    matcher.reverify_filters(result);
    partial_matches->move(result);
    if (!partial_matches->n) return 0;
  }
  matcher.cannonicalize_matches(*partial_matches, is_closure, partial, matches, visibility_point, args);
  if (matcher.vk) vk_check(matcher, verdict_keys, args, matches);
  return matches.n;
}

//
// Build dispatch tables
//

static void insert_fun(FA *fa, Fun *f, Sym *arg, Sym *s, MPosition &p) {
  MPosition *cpnum = cannonicalize_mposition(p), *cpname = 0;
  if (arg->name && !arg->is_constant && !arg->is_symbol) {
    MPosition pp(p);
    pp.set_top(arg->name);
    cpname = cannonicalize_mposition(pp);
  }
  for (MPosition *cp = cpnum; cp; cp = cpname, cpname = 0) {
    if (fa->patterns->types_set.set_add(s)) fa->patterns->types.add(s);
    if (!s->match_type) {
      s->match_type = new MType;
      fa->patterns->mtypes.add(s->match_type);
    }
    Vec<Fun *> *funs = s->match_type->funs.get(cp);
    if (!funs) {
      funs = new Vec<Fun *>;
      s->match_type->funs.put(cp, funs);
    }
    funs->set_add(f);
  }
}

static void build_arg(FA *fa, Fun *f, Sym *a, MPosition &p) {
  insert_fun(fa, f, a, dispatch_type(a), p);
  if (a->is_pattern) {
    p.push(1);
    for (Sym *aa : a->has) build_arg(fa, f, aa, p);
    p.pop();
  }
  p.inc();
}

static void build_patterns(FA *fa, Fun *f, int add) {
  MPosition p;
  p.push(1);
  insert_fun(fa, f, f->sym, f->sym, p);
  for (Sym *a : f->sym->has) build_arg(fa, f, a, p);
  if (add) sym_match_cache.clear(), vk_clear(), prefilter_memo_clear();
}

void add_patterns(FA *fa, Fun *f) { build_patterns(fa, f, 1); }

void build_patterns(FA *fa) {
  fa->patterns = new Patterns;
  for (Fun *f : fa->pdb->funs) build_patterns(fa, f, 0);
}

//
// Build argument positions (MPosition)s for functions
//

static MPosition *build_arg_position(Fun *f, Sym *a, MPosition &fpp, MPosition *up) {
  MPosition *fcpp = cannonicalize_mposition(fpp), *fcnp = 0;
  if (up) {
    assert(!up->down || up->down == fcpp);
    up->down = fcpp;
  }
  if (a->name && !a->is_constant && !a->is_symbol) {
    MPosition fnp(fpp);
    fnp.set_top(a->name);
    fcnp = cannonicalize_mposition(fnp);
    f->named_to_positional.put(fcnp, fcpp);
  }
  for (MPosition *fcp = fcpp; fcp; fcp = fcnp, fcnp = 0) {
    f->arg_positions.add(fcp);
    if (!a->var) a->var = new Var(a);
    a->var->is_formal = 1;
    f->arg_syms.put(fcp, a);
    if (fcp == fcpp) {
      if (is_Sym_OUT(a)) f->out_positions.add(fcpp);
      f->positional_arg_positions.add(fcpp);
      if (a->is_pattern) {
        MPosition local_fpp(fpp);
        local_fpp.push(1);
        MPosition *prev = 0;
        for (Sym *aa : a->has) {
          MPosition *next = build_arg_position(f, aa, local_fpp, up);
          if (prev) {
            assert(!prev->next || prev->next == next);
            prev->next = next;
          }
          prev = next;
          up = 0;
          local_fpp.inc();
        }
        local_fpp.pop();
      }
    }
  }
  return fcpp;
}

MPosition *build_arg_positions(Fun *f, MPosition *up) {
  MPosition fpp;
  MPosition *cp = cannonicalize_mposition(fpp);
  if (up) {
    assert(!up->down || up->down == cp);
    up->down = cp;
  }
  fpp.push(1);
  MPosition *prev = 0;
  for (Sym *a : f->sym->has) {
    MPosition *next = build_arg_position(f, a, fpp, up);
    if (prev) {
      assert(!prev->next || prev->next == next);
      prev->next = next;
    }
    prev = next;
    up = 0;
    fpp.inc();
  }
  for (MPosition *p : f->positional_arg_positions) {
    Sym *s = f->arg_syms.get(p);
    f->args.put(p, s->var);
  }
  f->rets.add(f->sym->ret->var);
  return cp;
}

void build_arg_positions(FA *fa) {
  for (Fun *f : fa->pdb->funs) {
    build_arg_positions(f);
    if (f->is_varargs) varargs_funs.set_add(f);
  }
}

void log_dispatch_cs_match(Matcher &matcher, Vec<CreationSet *> &csargs, MPosition &app, Vec<Fun *> &local_matches) {
  if (!logging(LOG_DISPATCH)) return;
  log(LOG_DISPATCH, "%d- destructure_level: %d candidates: %d arguments: %d\n", matcher.send->var->sym->id, app.pos.n,
      local_matches.count(), csargs.n);
  for (int i = 0; i < csargs.n; i++) {
    Sym *s = csargs[i]->sym;
    log(LOG_DISPATCH, "%d- arg %d : ", matcher.send->var->sym->id, i);
    if (s->name)
      log(LOG_DISPATCH, "%s\n", s->name);
    else if (s->constant)
      log(LOG_DISPATCH, "%s\n", s->constant);
    else
      log(LOG_DISPATCH, "%d\n", s->id);
  }
}

void log_dispatch_funs(Matcher &matcher, Vec<Fun *> &funs) {
  if (!logging(LOG_DISPATCH)) return;
  log(LOG_DISPATCH, "%d- candidates:\n", matcher.send->var->sym->id);
  if (funs.n > 10) {
    log(LOG_DISPATCH, "%d- too many candidates: %d:\n", matcher.send->var->sym->id, funs.count());
    return;
  }
  for (int i = 0; i < funs.n; i++) {
    Sym *fn = funs[i]->sym;
    if (fn->filename() && fn->line() > 0)
      log(LOG_DISPATCH, "%d- %d: %s:%d Sym: %d\n", matcher.send->var->sym->id, i + 1, fn->filename(), fn->line(),
          fn->id);
    else
      log(LOG_DISPATCH, "%d- %d: _:-1 Sym: %d\n", matcher.send->var->sym->id, i + 1, fn->id);
  }
}

void log_dispatch_matches(Matcher &matcher, Vec<PMatch *> &matches) {
  if (!logging(LOG_DISPATCH)) return;
  Vec<Fun *> funs;
  for (PMatch *m : matches) if (m) funs.add(m->fun);
  log_dispatch_funs(matcher, funs);
}
