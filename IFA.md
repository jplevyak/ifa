# IFA — Iterative Flow Analysis

A working reference for LLMs (and humans) maintaining the IFA implementation
in this tree. Pairs the 1994 OOPSLA paper ([ifa-submit.pdf](../ifa-submit.pdf),
Plevyak & Chien) and its 2026 successor ([IFA_2026.md](IFA_2026.md)) with the
actual code in `ifa/analysis/`.

The reader is expected to know SSA, points-to / type-inference style flow
analysis, and ML/Self-style polymorphic OO. This document is an implementation
map; for the formal algorithm, invariants, and empirical evaluation of the
current design, see [IFA_2026.md](IFA_2026.md).

---

## 1. What IFA is, in one paragraph

**IFA is a simultaneous data and control flow analysis based on abstract
interpretation against a type-value lattice.** It starts with the
**minimum** function contours (`EntrySet`) and data contours
(`CreationSet`) and proceeds **in passes**, splitting them strictly on demand
to increase precision — by argument types, by demand-driven CreationSet
partitioning (`CS_DEF_PARTITION`), by dispatch violations, and (as a last
resort) by constant demand.

It is for high-level object-oriented and functional languages where data
flow and control flow are mutually dependent: object types decide dynamic
dispatch targets, which decide which code runs, which produces the next
round of object types. Neither can be computed first, which is what
*simultaneous* means here. Classical k-CFA and OPS pre-commit to a fixed
abstract representation (a fixed number of contours per program point)
before the analysis runs; IFA starts minimal (≈0-CFA) and, where the
result is too imprecise, **iteratively refines the abstract domain** and
re-runs until a fixed point is reached. The paper reports much better
precision than 0-CFA/OPS at competitive cost (Tables/Figures 12-17), with
80-100% of dynamic dispatch sites statically bound.

### 1.1 The splitting rule — the one that keeps getting forgotten

**A contour is NEVER split because a surrounding contour was split.
Splitting is only ever on demand.**

A contour exists because something *observed a distinction that required
it*. Splitting driven by structure — because the enclosing function
contour split, because the allocation site is distinct, because the shape
of the IR happened to fan out — is a defect, however well it converges,
and however good the resulting precision looks. Precision bought
structurally is contours nobody asked for.

The rule constrains the two contour kinds in opposite directions, and the
direction is easy to invert by accident:

- Splitting an `EntrySet` must not, by itself, create `CreationSet`s.
- Splitting an `EntrySet` **is** a legitimate *means* to an end: you split
  a function contour **so that** creation points separate and a demanded
  `CreationSet` split becomes possible. That is the ES split serving the
  CS split, not causing it.

**Both sides now start minimal:**

- **EntrySets start minimal** — one per function on the first pass — and
  split on demand. A program calling `f(1)` and `f(2.5)` gives `f` exactly
  two contours, which is what its argument types asked for.
- **CreationSets also start minimal** — one per class `Sym`
  (**`PYC_CSDCPA1=2`, the default**; fixed-arity tuples are partitioned by
  `static_arity`, which is representability, not provenance, `ifa/132`), and
  split-child EntrySets reuse their parent's CreationSet
  (**`PYC_CSPARENTFIRST=1`, the default**). Previously `creation_point`
  memoized per *(allocation site × contour)*, fragmenting data contours
  structurally (`ifa/128`, `ifa/129`).

Two cautions, both learned by measurement:

- "every ES split multiplies CreationSets as a side effect" was true under
  the old maximal start, but is NOT reliable per-change: `PYC_ESBLOCK`
  (an ES split serving a CS split) mints *fewer* CreationSets through
  `creation_point`, not more.
- Reducing the CreationSet count is not automatically progress. Merging
  tuple CreationSets across arities costs ten corpus programs; arity is
  representation (`ifa/132`), not provenance.

*(`PYC_CSSPLIT=1` — a CreationSet following an ES split by construction —
was REMOVED 2026-09-08, `ifa/146 A`. Stage 3 `SETTER` / `SETTER_OF_SETTER`
was RETIRED 2026-11-26, `ifa/196`.)*

**How to tell the difference when reviewing a change.** Ask what OBSERVED
the distinction. A type violation at a use site, an unresolved multi-function
dispatch, a numeric mix, or an element/member union with no representation —
those are demands. "The enclosing contour split", "this is a different
allocation site", "two writers differed", or "the receiver differs" are not;
they are structure, facts, or provenance (§11.0).

---

## 2. Vocabulary cheat-sheet (paper ↔ code)

| Paper term | Code type | Notes |
|---|---|---|
| program text variable `x` | `Sym *` / `Var *` | `Sym` is the symbol, `Var` is the usage in IF1 |
| flow value | `CreationSet *` (CS) | A specific allocation site / concrete shape |
| abstract type (set of flow values) | `AType *` (`Vec<CreationSet*>`) | Canonicalized & hash-consed |
| contour | `EntrySet *` (ES) for functions; `CreationSet *` for objects | What gets "split" |
| flow edge | `AVar` forward/backward links | `flow_vars`, `flow_var_to_var` |
| call edge | `AEdge *` | Connects an `EntrySet` to another `EntrySet` |
| function (callee specialization) | `EntrySet *` | One ES = one specialization of one `Fun` |
| object/instance (CreationSet) | `CreationSet *` | A canonical creation/allocation contour |
| `Func(c)` (function contribution) | union over edges in `EntrySet::edges` | drives `analyze_edge` and dispatch |
| `Conf(c)` (call contribution) | `add_send_edges_pnode` | maps caller contours to callee contour |
| `Object(c)` (object contour) | `CreationSet` with its `var_map` / `vars` | object inspection |
| `AssignSet(v,Val)` / `Path(v)` | `build_cs_flow_graph_over` + `callctx_step` / `heap_pts` (`CS_DEF_PARTITION`) | replaced `Setters` / `mark_map` (`ifa/146`, `ifa/196`); see §6 |
| Split (function, contour, data) | `split_entry_set`, `split_edges`, `split_css_by_defs`, `split_ledger` | see §6 |
| Concretize / clone | `clone.cc` (`determine_clones`, `clone_functions`) | post-pass that maps the abstract analysis back into concrete types/functions for codegen |

`AVar` = (`Var`, contour) pair. `make_AVar(Var, EntrySet*)` chooses the right
contour automatically: globals → `GLOBAL_CONTOUR`, nested-function vars →
the appropriate display entry, internal vars → the entry set itself.

---

## 3. The algorithm at a glance

The implementation in `ifa/analysis/` directly mirrors the paper:

```
FA::analyze(top)                        // fa.cc
  initialize()                          // TypeWorld, basic types, primitives, patterns
  top_edge = make_top_edge(top)         // + make_export_edge for exported funs
  analyze_to_convergence():
    do:
      clear_results() (or selective)    // reset derived flow to ⊥; keep decisions
      initialize_pass()
      enqueue(top_edge, export_edges)
      defer_flow = true
      while (edge || flow || send || es worklists):
        drain edge_worklist             // analyze_edge()
        drain flow_worklist             // push_forward() (batched, ifa/186)
        drain send_worklist             // add_send_edges_pnode()
        drain es_worklist               // add_es_constraints()
      complete_pass()                   // collect violations, compute_es_can_raise
      reanalyze(phase=1)                // structural frontend repair (e.g. field promotion)
      else extend_analysis()            // §6 — demand-driven split stages + re-merge
      else reanalyze(phase=2)           // type-reading repair (e.g. numeric coercion)
      else apply_unbound_fills / retract_derived_state / decide_overwritten_stores
    while (any acted || raise_grew || arity_flipped) && pass <= pass_limit
  if ifa_fa_inline:
    simple_inlining() → analyze_to_convergence()   // second convergence on cleaner IR
  mark_fat_avars() / set_void_lub_types_to_void() / remove_unused_closures()
  report_analysis_errors()
```

Then (separately):

```
clone(fa)                              // clone.cc:1024
  initialize()                         // build called_ess, called_css maps
  determine_layouts()                  // ivar offsets
  determine_clones()                   // ES/CS equivalence fixed point
  build_concrete_types()               // SUM / RECORD / TAGGED / Type_FUN, etc.
  clone_functions()                    // duplicate Fun for each equiv class, rebuild calls
```

The flow loop is essentially 0-CFA per iteration. The novelty lives in
`extend_analysis()` — the splitter that refines the abstract domain and
re-runs the flow loop.

---

## 4. Core data structures (header: `ifa/analysis/fa.h`)

### `AType : public Vec<CreationSet*>`
The lattice element: a *set* of concrete creation sites (≈ "this value
could be one of these objects/constants"). Constants are summarized into
their base type once the cap `num_constants_per_variable` (default 1) is
exceeded — see `type_cannonicalize`. Hash-consed via `cannonical_atypes`,
so pointer equality on `AType*` means semantic equality. Three memoized
binary ops: `union_map`, `intersection_map`, `diff_map`.

Empty `AType` = `bottom_type`. There is no single `top_type` element; the
named `top_type = union(any_type, void_type)`. `unknown_type`, `any_type`,
`void_type`, `bool_type`, `true_type`, `false_type`, `size_type`,
`anyint_type`, `anynum_kind`, `symbol_type`, `string_type`, `tuple_type`,
`function_type` are all module-level (`fa.cc:29-45`) and built once in
`initialize()` (`fa.cc:2792`).

### `CreationSet` (CS)
One per allocation contour. Holds:
- `sym` (the kind, e.g. `sym_closure`, `sym_tuple`, user class) and `type`
  (the concrete type assigned after cloning).
- `vars` — instance variables as `AVar`s (each `AVar` bound to **this CS**
  as its contour).
- `var_map` — name → ivar AVar (used by `P_prim_period` / `P_prim_setter`).
- `defs` — every `AVar` that creates this CS (`creation_point` populates).
- `ess` — entry sets restricted by this CS, `es_backedges` — ES backedges.
- `equiv` (clone.cc) — equivalence class for cloning.
- `split` — parent CS this one was split from.
- `closure_used`, `tuple_able`, `clone_for_constants` — feature flags set
  during analysis.

CSes are *shared per (Sym, creation context)* — multiple AVars can point
at the same CS. Creation goes through `creation_point(AVar v, Sym s, int n)`
(`fa.cc:267`).

### `EntrySet` (ES)
One per function specialization. Holds:
- `fun` — the underlying `Fun*`.
- `args`, `rets`, `filters` (per-position `AType*` filter for arg dispatch).
- `edges` — incoming `AEdge`s.
- `out_edges`, `out_edge_map` — outgoing calls; map is `PNode → vec<AEdge>`.
- `creates` — CSes allocated in this ES.
- `display` — lexical-parent chain for nested functions (one per nesting
  level). Critical for closure semantics.
- `live_pnodes` — PNodes actually exercised.
- `backedges`, `es_cs_backedges`, `cs_backedges`,
  `pending_es_backedge_map` — recursion bookkeeping used by splitting.
- `split` — parent ES this one was split from.
- `equiv` (clone.cc) — equivalence class for cloning.

### `AEdge`
A call edge: `from` ES → `to` ES, via a specific `pnode`, applying a
particular `match : Match*`. `args` is the positional arg map; `rets` is
the per-result `AVar`. `filtered_args` are post-filter AVars used to gate
flow when an ES has type filters on its arguments.

### `AVar`
The flow node for `(Var, contour)`. The flow graph lives here:
- `forward` / `backward` — pointer-set of `AVar`s data flows to/from.
- `gen` — types this AVar generates locally (constants, creation points).
- `in` — accumulated types arriving via `forward` edges + `gen`.
- `out` = `in ∩ restrict` (filtered).
- `restrict` / `restrict_pred` / `restrict_pred_cls` — upper-bound filter and
  dynamic narrowing predicates (`RP_IsNilType`, `RP_IsNotNilType`,
  `RP_IsInstanceOf`, `RP_NotInstanceOf`) re-evaluated as `in` grows (`ifa/026`).
- `lvalue` — paired lvalue AVar for assignment.
- `container` — for elements/members of compound objects (`set_container`).
- `arg_of_send` — AVar dependencies for send (call) re-evaluation.
- `cs_map` — per-Sym CS map for `creation_point` (persists across passes).
- `num_coerce` — permissive numeric widening target (set between passes, off under `--strict`).

### `ATypeViolation`
Recorded when something doesn't type-check: kind ∈ {PRIMITIVE_ARGUMENT,
SEND_ARGUMENT, DISPATCH_AMBIGUITY, MEMBER, MATCH, NOTYPE, BOXING,
CLOSURE_RECURSION}. Splitting tries to resolve these; survivors are
reported via `if1->callback->report_analysis_errors` and `show_violations`.

### `FA`
Owns: `funs`, `ess` / `ess_set`, `css` / `css_set`, `top_edge`, the
`PDB *pdb` and (post-pass) `CDB *cdb`. Tunables: `num_constants_per_variable`,
`tuple_index_base`, `permit_boxing`, `no_unused_instance_variables`.

---

## 5. The flow loop (`fa.cc`)

### 5.1 Top edge
`make_top_edge(top)` (`fa.cc:2099`) creates a synthetic `AEdge` whose `to`
ES is the entry contour for `main`. `refresh_top_edge` plumbs
`sym___main__` so the iteration has a starting position. The top edge is
re-enqueued at the start of every pass — `initialize_pass()` doesn't clear
ES/CS state, only violation state, so cached structure carries over.

### 5.2 Worklists
Four per-`FA` queues live on `FA` (`fa.h`):
- `edge_worklist : Que<AEdge>` — new/changed call edges.
- `flow_worklist : Que<AVar>` — AVars whose `out` changed, drained in batch ahead
  of sends when `fa->defer_flow` is true (`ifa/186`).
- `send_worklist : Que<AVar>` — sends whose receiver/arg `out` changed.
- `es_worklist   : Que<EntrySet>` — ES needing re-scan (e.g. an `if`'s
  predicate produced a new value, so dead-code analysis must redo).

Each item carries an `in_*_worklist` bit so it isn't double-enqueued; the
bit is cleared on pop. The order in `analyze_to_convergence`'s inner loop is:
drain edges → drain flow → drain sends → drain ES, repeat until all empty.

### 5.3 Per-edge analysis (`analyze_edge`, `fa.cc:2033`)
1. `make_entry_set(e, edges)` — pick (or build) the target ES. May
   produce more than one edge (one per CS when splitting on dispatch).
2. For each chosen edge `ee`:
   - **Filter check**: skip if `type_intersection(actual, formal_filter)
     == bottom_type` — this argument can't take the filter.
   - For each positional position `p`: flow `actual → filtered → formal`,
     where `filtered` is an extra AVar that materializes the filter so
     splitting can blame causality. Hook `container` for nested args (§4
     `set_container`). Closures point `filtered` back at the closure CS.
   - Materialize a continuation AVar if needed.
   - Flow the ES's `rets` back into the call site `e->rets`.
   - First time this ES is touched: `add_es_constraints(ee->to)` — walk
     every PNode, build per-Code constraints (`add_pnode_constraints`).

### 5.4 PNode constraints (`add_pnode_constraints`, `fa.cc:1934`)
Dispatch on `code->kind`:
- `MOVE` — direct `flow_vars`.
- `SEND` — `add_send_constraints` (cheap, type-independent) + queue
  `add_send_edges_pnode`.
- `IF` — mark predicate AVar `is_if_arg`; the predicate's `update_in`
  enqueues the ES so liveness/branch-folding can refine.
- `LABEL` / `GOTO` — nothing to do here; CFG is in `PNode`.
- `phi` / `phy` — pre-collected lists are walked at constraint time.

### 5.5 Send semantics (`add_send_edges_pnode`, `fa.cc:1499`)
Non-primitive sends go through pattern matching (Match library):
`all_applications` enumerates the receiver's possible CSes and for each
calls `application`, which:
- If the CS is `sym_closure` (i.e. a partial application capturing args
  and a callable) → `partial_application`: tack the captured args on and
  recurse into the captured function.
- Otherwise → `function_dispatch`: run `pattern_match`, then
  `make_AEdges` per matching `Match` (and possibly synthesize a
  `make_closure` if the match is partial).

Primitive sends inline a large switch over `Prim::index`. Highlights:
- `P_prim_period` (`obj.sel`) — name lookup via `cs->var_map`. Methods
  are detected (intersection with `function_type`) and dispatched via
  `make_period_closure`.
- `P_prim_index_object` / `P_prim_set_index_object` — index into
  CSes; if the CS is `is_vector` flow goes through the element AVar
  (`get_element_avar`), else through the individual ivar AVars when the
  index is a constant.
- `P_prim_clone`, `P_prim_clone_vector` — `structural_assignment` copies
  ivars between a source CS and a fresh `creation_point(result, sym)`.
- `P_prim_isinstance`, `P_prim_issubclass`, `P_prim_typeof`,
  `P_prim_len`, `P_prim_sizeof[_element]`, `P_prim_coerce` — produce
  constant `true_type`/`false_type`/`make_size_constant_type` /
  `make_abstract_type` results when the answer is statically decidable;
  otherwise widen.
- Numeric primitives — type fold via `type_num_fold`, with constant
  folding via `fold_constant` when both arg AVars are singleton constants
  (single-element `AType`s with `imm.const_kind`).
- `P_prim_destruct` — recursive `destruct` against `t->has` produces
  MATCH violations on shape mismatch.

### 5.6 Inter-procedural propagation
`update_in(v, t)` (`fa.cc:199`) re-computes `out = in ∩ restrict`. If `out`
changed it:
1. wakes `arg_of_send` listeners (the send PNodes that depend on this
   AVar's value),
2. wakes the owning ES if `is_if_arg`,
3. propagates to every `forward` AVar.

This is the inner cycle of the abstract interpreter.

---

## 6. The iterative part (`extend_analysis`, `fa.cc:3707`)

Each completed pass runs `extend_analysis`. Returning `true` causes the
outer loop in `FA::analyze` to `clear_results()` and re-execute.

The active stages in `run_split_stages()` execute in priority order (earlier
stages are cheaper and finer; `FAPassStage` retains retired enum slots so
stage numbering stays stable):

0. **Stale-edge rerouting** — `reroute_uncovered_edges()`. Detaches edges
   whose target `EntrySet::filters` no longer cover their actuals after an
   upstream `CreationSet` split; mints nothing.

1. **Type-based ES splitting (`TYPE_CONFLUENCE`)** — `split_ess_for_type`
   → `decide_entry_set_split` → `apply_entry_set_split`. Detects confluences
   (`collect_type_confluences`) where distinct incoming edges deliver
   different base types into an AVar; routes each group through
   `fa->split_ledger` (preserving `es_preserves_filters`, with self-product
   complement eviction) to a durable product ES.
   **The hoist** (pyc issues/225, default since 2026-12-09): a confluence
   whose union is user classes sharing a user-defined ancestor, each
   carrying a class tag (`union_shares_user_ancestor`), is DECLINED. That
   union is legitimate polymorphism, dispatched by class tag at run time
   (shedskin's `virtualvars`). It is still split when a demand asks:
   - a field read whose type differs by class, or a call whose targets
     return different untagged results by class, exempts the receiver and
     every formal upstream bringing the whole union
     (`receiver_reads_correlated_field`);
   - a violation backtracks through a field load, a field write, a formal
     forming the union, or a class-dispatched call to the receiver, and
     partitions it by class (`backtrack_class_union`);
   - route 4 partitions the `self` of a hoisted contour that is a demanded
     CreationSet's single creation point (`dict.__init__`'s list).

2. **~~Mark-based ES splitting (`MARK_TYPE`)~~ — REMOVED** (`ifa/146 D`).
   Mark distance is provenance.

3. **Unified demand-driven data splitting (`CS_DEF_PARTITION`, Route 4)** —
   `split_css_by_defs(!analyze_again)`. Runs in Stage 3's slot *before*
   Stage 5 (`VIOLATION`) so CreationSet unions are resolved before violation
   splitting shreds callers (`ifa/196`). Nominates CreationSets with an
   irrepresentable element/member union, unresolved multi-function receiver
   or callee dispatch (`sos_dispatch_demanded`), numeric mix, or violation
   backward reach (`viol_reach`). Uses a call-context-matched backward heap
   walk (`build_cs_flow_graph_over`, `callctx_step`, `heap_pts`) and applies
   multi-def assign-set partitioning, blocking-ES splits (`find_blocking_es`),
   parent-first `JOINSPLIT` (`ifa/176`), owner-chain splitting (`CSOWNER`,
   with `(type, member-slot)` fallback for symmetric containers), `defs == 1`
   factory climbs (`es_climb_to_choice` / `split_es_by_call_site`), and
   `UNTAGGED_DISPATCH`: a send codegen cannot dispatch because two of its
   receivers carry no class tag and no header test separates them (two
   contours of one function over one untagged sym, or, since pyc
   issues/222, two functions over untagged receivers such as `str` and
   `list`). It names a CreationSet whose content holds both, or else the
   formal, in the nearest contour on the receiver's backward walk, that
   holds two or more receiver CreationSets of one class supplying the
   union, and splits that formal per receiver CreationSet (`split_edges`).
   This is the demand-driven form of `PER_CS_RECEIVER` below.
   `JOINSPLIT` also answers a violation's backward reach when every
   creation point is in a contour the constant demand split
   (`es_wants_any_constants`; `PYC_JOINVIOL=0` turns it off): langwb's
   units read a constant exponent from a record field, and the parent-first
   join would merge the exponents of two split contours.
   **Demands a front end names.** When nothing above acted, three actuators
   answer demands a front end makes before `ifa_analyze`:
   `ifa_demand_store_separation(type)` (`split_css_by_stores`: a
   CreationSet of `type` whose creation points some stores reach and
   others don't splits into the written and the unwritten, so a language
   can share the unwritten ones) and `ifa_demand_root_separation(type,
   root)` (`split_css_by_roots`: objects of `type` reached from different
   roots, a language's tasks, get CreationSets apart; the split climbs
   breadth first over live callers to the nearest contour whose callers
   differ in roots), and `ifa_demand_site_separation(type)`
   (`split_css_by_sites`: objects of `type` made at different creation
   points get CreationSets apart, for a language that names an object by
   where it is made). `ifa_demand_content_separation(held)` is no actuator of
   its own: it makes a type confluence on the content of a CreationSet that
   may hold a `held`, at any depth, a demand for the partition above
   (`holds_content_demanded`), which otherwise declines a confluence nothing
   observes. Each splits only
   where the program makes the distinction; a front end that names
   nothing (pyc) is unaffected.
   *(Retired: `SETTER` and `SETTER_OF_SETTER` — `Setters`, `AVar::setters`,
   `AVar::setter_class`, `compute_setters`, `split_ess_setters`, `split_css`,
   `split_for_setters_of_setters` — deleted 2026-11-26, `ifa/196`.)*

4. **~~Setter+marks splitting (`MARK_SETTER` / `MARK_SETTER_OF_SETTER`)~~ —
   REMOVED** (`ifa/146 D`).

5. **Violation-driven splitting (`VIOLATION`)** — `split_for_violations`.
   (`repair_filtered_edge_coverage()`, which routes valid CreationSets that
   fit no filtered edge, used to run here; it now runs whenever stage 1 is
   idle, pyc issues/226.) Traces `type_violations` backward
   (`collect_violation_imprecisions`, capped at `PYC_VIOLATTEMPTS=2` futile
   attempts per `Var`) and runs `split_ess_for_type(..., SPLIT_DYNAMIC)` /
   `split_edges` (2-group split with deduplicated `targets`, declining
   identical slot signatures and non-receiver same-class clone splits on
   methods).

6. **Annotated per-receiver splitting (`PER_CS_RECEIVER`)** —
   `split_for_per_cs_method_receivers` (`ifa/045`). Method contours per
   receiver CreationSet for classes marked `clone_methods_per_cs` (9
   remaining frontend annotations, tracked for removal in `ifa/134`).
   *(Retired: `CSM_ELEMENT_CS` and `CARTESIAN_PRODUCT` — deleted `ifa/146`.)*

7. **Constant-demand splitting (`CONST_DEMAND`)** —
   `split_for_constant_demand` (`ifa/151`). Last resort when the type ladder
   is idle and violations remain: separates edges on constant values that
   resolve a branch or heterogeneous tuple lookup.

8. **Quiescent contour re-merge** — `merge_equivalent_entry_sets()` (on by
   default) and `merge_equivalent_creation_sets()` (`PYC_CSMERGE=1`) collapse
   contours whose converged state is identical when `analyze_again == 0` and
   `type_violations` is empty (`ifa/170`).

If no stage acted (`analyze_again == 0`), the analysis is at a fixed point:
`clear_results()` is NOT called, the outer loop exits, and we move to cloning.

A dup-aware stall guard (`stall_limit`, `nonimprove_limit`,
`zero_viol_stall_passes`) and hard cap (`IFA_PASS_LIMIT = 200` in `fa.h`)
bound pathological inputs. When tripped, `FA::pass_limit_hit` is set and
remaining violations are reported.
The guard's baseline (`best_violations` and both counters) restarts when
a pass reaches a function for the first time: a violation count compares
only across passes over the same code. Each restart needs a function never
reached before, so the number of restarts is bounded (pyc issues/225).
A pass after a backtrack nomination is not counted as non-improving (the
split it asked for is still settling, ifa/152), except on a plateau: while
the violation count has not moved, a pass keeps that grace only if it
nominates a CreationSet not already nominated on the same plateau.

### Splitting bookkeeping
`record_backedges` propagates `pending_es_backedge_map` so a child ES
inherits its parent's recursion bookkeeping. `is_es_recursive`,
`is_es_cs_recursive` (`fa.cc:2905`-`2927`) cache "this ES participates in a
recursion SCC" so the splitter doesn't try to split inside a cycle (paper
§6.1 — recursion limits splitting on recursive structures).

`update_display` keeps the lexical display correct as ESes get cloned
for nested functions. Since
[issues/100](issues/closed/100-FA-display-removed-from-contour-identity.md) that
is *all* it does: the display is built from the first edge to reach a
contour and consumed only by `make_AVar`'s enclosing-scope resolution
(and `clone.cc`'s equivalence). It is deliberately **not** part of
contour identity — there is no consistency assert and no compatibility
check keyed on it, so two edges with different lexical displays may share
a contour and resolve enclosing-scope Vars through the first stamp.

---

## 7. Constants, primitives, and numeric folding

- Primitives are declared in `if1->primitives`, initialized in
  `initialize_primitives()`. Each `Prim::args[]` is an `AType*` filter
  (constructed from `PRIM_TYPE_*` codes — `ANY`, `STRING`, `SIZE`,
  `TUPLE`, `CONT`, `REF`, `ANY_NUM_A/B`, `ANY_INT_A/B`, `ALL`).
- Constant folding for binary numeric primitives: only triggers when both
  arg AVars have `out->n == 1` (singleton AType) and that single CS has
  `sym->imm.const_kind` set. See `fa.cc:1555`-`1566`.
- `coerce_num` (`fa.cc:314`) is the C-style usual-arithmetic-conversion;
  it never narrows.
- `type_cannonicalize` enforces `num_constants_per_variable` (default 1):
  if a variable would hold more than the limit of distinct constants, the
  type is widened to the base type. This is a precision/cost knob.
- `make_size_constant_type(n)` / `make_constant(imm, sym)` — used to
  feed the constant lattice when something is statically known
  (e.g. `len(tuple)` → exact size).

---

## 8. From flow to code: cloning (`clone.cc`)

After analysis the world is described in terms of `AVar` × contour pairs,
but the IF1 IR needs concrete `Sym`s and `Fun`s for codegen. `clone()`
collapses equivalent contours and synthesizes concrete types.

See [CLONE.md](CLONE.md) for the full algorithm + implementation walk
(paper: Plevyak & Chien, "Type Directed Cloning for Object-Oriented
Programs", LCPC '95, `clone-lcpc95.pdf`). Quick summary of how the two
pieces connect:

- `clone()` consumes `fa->ess` / `fa->css` / `fa->funs` plus all the
  per-AVar state IFA produced, and writes back `cs->type`, `av->type`,
  `Fun::calls`, `Fun::called`, plus possibly new cloned `Fun`s.
- It assumes IFA has reached a fixed point (`extend_analysis` returned
  false) and that `fa->ess_set` / `fa->css_set` are populated.
- It calls back into the frontend via `if1->callback->make_LUB_type`
  whenever it needs to collapse a mixed-type AVar into a single Sym.

CDB (`cdb.h`/`cdb.cc`) is a *compilation database* — sketched but not
fully wired (`write_cdb` returns -1). The intent (paper §6, "additional
language features") is to feed last run's profile/ES info back into the
next run for incremental analysis. Currently inert.

PDB (`pdb.h`/`pdb.cc`) is a tiny program-wide function table holding the
IF1 instance and `LoopGraph`. `pdb` is a process-wide singleton.

---

## 9. Hooks the analysis depends on

`fa.cc` reaches into:

- `if1->callback->finalize_functions()` — called once in `initialize()`
  before any types are built. Frontends must have populated `Fun`s and
  symbols by this point.
- `if1->callback->reanalyze(type_violations)` — the outer `do/while` in
  `FA::analyze` calls this; a frontend can force another pass even when
  `extend_analysis` thinks we're done (used for late constraint discovery).
- `if1->callback->make_LUB_type(sym)` — clone.cc uses this when a SUM
  type collapses into a real union/LUB sym understood by codegen.
- `if1->callback->report_analysis_errors(type_violations)` — frontend-
  formatted diagnostics.

The pattern library (`pattern.cc`) owns `pattern_match`,
`build_arg_positions`, `build_patterns`, `cannonicalize_mposition`,
`Match::merge`. IFA treats it as opaque; it produces the `Match*` objects
that drive `make_AEdges`.

---

## 10. Build, run, debug

- Build: `make` from `ifa/` (clang++, llvm-config, Boehm GC, PCRE,
  dparser). See `AGENTS.md`.
- Run analysis on a V program: `./ifa tests/<x>.v`. Add `-d`/`-v` for
  debug/verbose, `-l <flags>` for selective log channels — the splitter
  uses `LOG_SPLITTING` extensively.
- `IFA_LLVM=1 ./ifa <x>.v` switches to the LLVM backend.
- Useful pretty-printers (debugger entry points):
  `pp(AVar*)`, `pp(AType*)`, `pp(CreationSet*)` at the very end of
  `fa.cc`, and `fa_print_backward`, `fa_dump_var_types`, `fa_dump_types`,
  `show_avar_call_tree`, `show_violations`.
- `write_code_exit` (global int, `fa.cc:25`) lets you dump IF1 after
  a particular pass and stop — set it from gdb to bisect.

The verbose pass summary line printed each pass:

```
PASS N COMPLETE: T sec, flow F (%), match M (%), extend E (%)
```

If `match` dominates, pattern dispatch is the cost; if `extend`
dominates, splitting is. The paper (§6.2) notes IFA is empirically
"close to" the same complexity as 0-CFA — extend cost is usually low.

---

## 11. Commentary, gotchas, open issues

These are notes for whoever maintains this code next.

### 11.0 Contour identity keys on types only — provenance is never the answer

**Author's directive.** Contour identity — `EntrySet` or `CreationSet` —
may key on **deduced types and CreationSet partitioning only**. Where a
value came from is never a component of it, and "record where it came from
so we can separate it later" is never the design.

Provenance is anything answering *where did this come from* rather than
*what is this*: allocation site (`v->var->id`), the lexical display
(`EntrySet::display`), mark distance, recursion depth, which module a
creation point lives in, a per-write tag naming the container a value
passed through.

A third category is legitimate and is not provenance: what the target
language can **represent** — arity, member width, `None` beside a scalar.
Those may participate in identity, and language-specific ones belong
behind `IFACallbacks` (the `bool_is_numeric()` precedent), not baked into
`fa.cc`. `ifa/issues/132`'s title is exactly that distinction.

The test: **does this rule encode what the deduced types ARE, where the
value CAME FROM, or what the target can REPRESENT?** Only the middle one
is banned.

**Corollary.** A merge you cannot undo is not a reason to record
provenance — it is a reason to split coarser and let the analysis
re-derive. `analyze_to_convergence` resets *before* every pass
(`clear_results`), so derived ATypes are already re-derived from bottom;
only the DECISIONS persist -- the CreationSet assignment (`av->cs_map`,
which `split_css` can re-point), the EntrySets and each call edge's binding
to one (`AEdge::to`), and the split ledger (ifa/issues/111). Wholesale splitting by creation point therefore costs
precision, not correctness. If the precision cost bites, the answer is a
finer demand test (shedskin's ladder tries no-confusion, confluence
partition and path partition before wholesale — all keyed on deduced
types), never an attribution record.

Every application of this rule has paid: removing the display from
compatibility checks cut contours 40-80% corpus-wide (ifa/100); retiring
mark-based splitting (`PYC_NOMARK`, default 1) gave −55% analysis time and
−12.3% contours; and the per-site `v<id>|` prefix in `cselem_shape_key` is
measured to fragment contour identity 2.53× (ifa/129).

See CLAUDE.md's "Provenance is never the answer", and ifa/issues 100, 128,
129, 132, 133.

### 11.1 Pointer-equality everywhere
`AType` is hash-consed in `TypeWorld::cannonical_atypes`. **All comparisons
assume canonicalized inputs.** Constructing an `AType` and forgetting to call
`type_cannonicalize` before storing it in a map will silently produce
duplicates that compare unequal. The public constructors (`make_AType`,
`make_abstract_type`) canonicalize for you; raw `new AType(...)` requires
manual `type_cannonicalize`.

### 11.2 Hidden invariants that aren't asserted
- `AVar::contour` is `EntrySet*` iff `contour_is_entry_set`; otherwise
  it's `CreationSet*` or `GLOBAL_CONTOUR` (sentinel value `(void*)1`).
  Lots of code casts based on this bit — getting it wrong corrupts the
  flow graph silently.
- `EntrySet::edges` is indexed by `AEdge*` pointer hashing (`EdgeHash`)
  but `EntrySet::out_edges` is a plain `Vec`. They overlap but aren't
  symmetric: `out_edges` gates which edges count for violation
  collection, while `edges` gates which edges contribute to splitting.
  Mixing them up is a recurring source of bugs.
- `make_AVar(Var, EntrySet)` for a non-internal global routes through
  `GLOBAL_CONTOUR`, which makes the global a true singleton.  Code that
  passes a real ES expecting a per-ES global will not get one.

### 11.3 Splitter stage-progress logging
The 8 stage-transition prints inside `extend_analysis`
("split_ess_for_type", "split_for_setters", …) route through
`log(LOG_SPLITTING, …)` like the rest of the splitter's logging.
Enable them with `-ls` on the command line. Previously these were
gated on the global `-d` flag via a `DEBUG_PRINT` macro; unified
onto the LOG_SPLITTING channel June 2026.

### 11.4 `IFA_PASS_LIMIT = 200`
Soft cap on outer iterations. The compile-time macro provides the
default for the runtime field `FA::pass_limit` — frontends override
the field for pathological inputs or fail-fast tests. On trip the
splitter forces termination, logs `PASS LIMIT … reached at pass … N
violations remain (mid-iteration)` on `LOG_SPLITTING`, and sets
`FA::pass_limit_hit = true`. `type_violations` is **not** cleared —
downstream consumers see the snapshot and can check
`pass_limit_hit` to distinguish "converged, these are the real
errors" from "we ran out of passes mid-iteration, treat as
indicative." Production benchmarks converge in single-digit passes
(paper Table 2) and the pyc corpus in under 100; shedskin needs more
(pyc issues/226), which is why it is 200; the cap stays soft because
existing programs with leftover violations are correctly handled by
the frontend (boxing fallback, diagnostic emission).

### 11.5 Compilation-database (CDB) is removed
The `cdb.{cc,h}` scaffolding and the `check_es_db` stub used to live
here as a half-built cache of analysis decisions from the previous
compile. Removed June 2026; intent and revival plan in
[notes/001-compilation-database.md](notes/001-compilation-database.md).
This is still the biggest latent optimization opportunity in the
analysis — and what the paper called the "compilation database"
feature.

### 11.6 Eager splitting / setter equivalence classes — removed
Three `#if 0` blocks (`initial_compatibility`,
`setters_classes_cannonicalize`, and the "group" pass inside
`compute_setters`) plus the supporting `SettersClasses`
infrastructure used to live here as breadcrumbs for an eager
entry-set splitting mode. Removed June 2026 along with the dormant
infra; intent in
[notes/002-eager-splitting.md](notes/002-eager-splitting.md). They
hinted at a planned eager-splitting mode that was deemed not worth
it for the benchmarks at the time.

### 11.7 `P_prim_meta_apply` and `P_prim_cast` transfer functions
Both transfer functions are structured `fail()` calls — they name
the primitive, report the source position when available, and
point at the design note. No live frontend currently emits either
prim (V grammar has no cast syntax; pyc never references
`prim_cast`; the `@meta_apply` send in `for1.v.code` is the
symbol-named builtin, not the primitive). The constants stay
because `clone.cc` references them. If you hit one of these
failures you've either fed IFA a hand-written `.ir` fixture or
added a new frontend path — see
[notes/003-cast-and-meta-apply-prims.md](notes/003-cast-and-meta-apply-prims.md)
for the original `#if 0` sketch, the missing dependencies, and
what reviving each prim would require.

### 11.8 Two `make_closure_var` overloads
`fa.cc:1090` and `fa.cc:1105`. Both legitimately needed (AVar vs Var
input). The pattern recurs: many helpers come in AVar and Var pairs.

### 11.9 `qsort_by_id`
Frequently called on Vecs of AVar/AEdge/EntrySet/CreationSet — gives
deterministic iteration order despite GC allocation jitter. Don't remove
"unnecessary" sorts; some downstream logic assumes ID order (notably the
splitter, where edge order affects which class wins a split).

### 11.10 GC discipline
Everything inherits `gc` (Boehm-GC tracked). No manual `delete`. But
`Vec<>` members own pointers and `clear()`s them lazily — be careful
when reusing a Vec across passes that you haven't kept a pointer-set
that contains stale entries. `clear_results()` in particular wipes a lot
of state; anything cached outside the FA must be recomputed.

### 11.11 "Boxing" handling
`fa->permit_boxing` defaults to false; mixed-basic-type AVars
(`mixed_basics`) become `ATypeViolation_BOXING`. Setting permit_boxing
true silences the violation but leaves codegen on its own to materialize
a union representation. Currently only used by frontends that opt in
explicitly.

### 11.12 NOTYPE reaching codegen
A live NOTYPE AVar is a fatal violation (ifa/158). What reaches codegen
untyped is therefore dead text, and codegen reads its Var as having no
type (`_CG_void`). `convert_NOTYPE_to_void()`, which used to void every
remaining bottom AVar under `fruntime_errors`, was deleted on 2026-11-07
(ifa/102): a census found it touched only values with a dead def and no
live use.

### 11.13 Tests
`ifa --test` runs 58 unit tests (including `lattice_test`, `roundtrip_test`,
`escape_test`, `vec_test`, and `ir_builder_test`), and `make -C ifa test-ir`
runs `ifa-test` across 17 IR/analysis/codegen phases (including `fa-init`,
`fa-converge`, `dispatch`, `clone`, `codegen-c`, and `codegen-llvm`).
`make -C ifa test_llvm` runs the V-language smoke test on both backends.

### 11.14 Code-style observations (suggestions, not edicts)
- Worklists and `TypeWorld` now live on `FA`, but module-level `::fa` and
  pass counters in `fa.cc` remain non-reentrant across concurrent threads.
- `EdgeHash` and `ATypeChainHashFns` still use hand-rolled mixers; pairwise
  pointer hashers (`PendingMapHash`, `ATypeViolationHashFuns`,
  `ATypeFoldChainHashFns`) use `combine_hash(uintptr_t, uintptr_t)`.

---

## 12. Where to read first when something's wrong

| Symptom | Start here |
|---|---|
| "type X bleeds where it shouldn't" | `update_in`, `flow_var_to_var`, `flow_vars` |
| "spurious dispatch ambiguity" | `function_dispatch` → `pattern_match`; check `Match::formal_filters` |
| "infinite analysis loop" | watch `analysis_pass`, set `write_code_exit`, inspect `extend_analysis`'s 5 stages |
| "wrong call target after cloning" | see [CLONE.md](CLONE.md) §13 |
| "constant not folded" | `type_num_fold`, check `out->n == 1` and `imm.const_kind` |
| "method lookup misses" | `P_prim_period` in `add_send_edges_pnode`, check `cs->var_map` |
| "closure variable not captured" | `make_closure`, `make_closure_var`, `update_display` |
| "nested function sees wrong outer scope" | `EntrySet::display`, `update_display`, `make_AVar` for nested vars |
| "violation reported but program is fine" | `collect_var_type_violations`, `mixed_basics`, NOTYPE/BOXING |
| "splitter never resolves the violation" | log `LOG_SPLITTING`; check which of the 5 stages declines, in order |

---

## 13. References

- [IFA_2026.md](IFA_2026.md) — Journal-article successor to `ifa-submit.pdf`,
  documenting the 2026 demand-driven, provenance-free IFA algorithm and its
  empirical evaluation on the 77-program Shedskin Python corpus.
- Plevyak, J. & Chien, A. "Iterative Flow Analysis", OOPSLA '94 (the
  PDF in this tree: [ifa-submit.pdf](../ifa-submit.pdf)). The code is a
  direct descendant.
- Shivers, O. "Control Flow Analysis in Scheme" — k-CFA / 0-CFA, the
  baseline IFA improves on.
- Oxhøj, Palsberg, Schwartzbach — type inference for OO via constraints
  (closure-analysis style, cited as related work in §8 of the paper).
- Agesen et al., Chambers & Ungar — Self-style customization, the
  cloning approach IFA's `clone.cc` mirrors.
