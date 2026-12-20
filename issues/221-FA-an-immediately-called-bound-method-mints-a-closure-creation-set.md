# 221 — FA: an immediately-called bound method mints a closure CreationSet per contour

**Opened 2026-12-16** from issues/196 (compiling shedskin with pyc). **Status:
open. Measured and designed; no code yet.**

## Symptom

On shedskin's `phase1.py`, CONST_DEMAND's split at pass 74 lets `getattr`
resolve. The visitor and the `cpp.py` translator become live, and the next
flow pass takes hours. lldb samples of that pass are all in call matching
(`pattern_match` / `find_best_matches` / `find_best_cs_match`), and the
CreationSet count grows by about 1,600 a minute during the pass.

`PYC_DBG_MINTCLASS=73` classifies every EntrySet and CreationSet created
from pass 73 on. The closure breakdown was added for this issue. At the end
of pass 74's flow:

```
ES: first_for_fun=197 split_child=265 origin_child=0 EXTRA=4
CS: minted=2423 (tuple=37 closure=2378; in_first_es=1171 child_parent_HAD=1234 ...)
closures: bound_called=2373 (parent_had 1229) bound_escaping=5 (2)
          other_called=0 (0) other_escaping=0 (0)
```

- **EntrySets are not the problem.** 265 are split children (the stage's
  demand), 197 are newly reached functions, and only 4 are unexplained.
- **98% of the new CreationSets are closures** (2,378 of 2,423).
- **2,373 of those closures are bound methods whose only use is to be
  called** (`x.f(args)`): a `P_prim_period` result whose every use is
  `rvals[0]` of a non-primitive send.
- 1,229 of the 2,373 were created in a split child whose split parent
  already had a closure for the same site.
- Only 5 escape (stored, passed or returned). No lambdas, nested defs or
  partials were created at all.

## Mechanism

`creation_point` (`fa.cc`, `if (s == sym_closure) goto Lunique`) gives every
closure a CreationSet unique to its *(site × contour)*. Every `x.f(args)` in
every new or split contour therefore creates a CreationSet. The call then
goes `application` → `partial_application` → `all_applications` → matching
over a callee type that is new every time. ifa/101 saw the same population
on linalg (closures were 61% of CreationSets and grew with the contour
count) and set it aside because the splitter never partitions on closures.
That was right for ifa/101's question. Here the cost is the matching, not
the splitting.

## Why "map the closure back to its split parent" is wrong for these

The obvious fix, given the project's rule that an ES split must not split
the CSs created in it, is to let a closure in a split child join its
parent's closure CS (the split-parent route, same site only). It was tried
as `PYC_CLOSUREPARENT=1` (temporary, uncommitted): 196 `make test` failures
on the C backend, 8 of them compile timeouts. The smallest repro:

```python
class Box:
    def __init__(self):
        self.items = []
    def put(self, v):
        self.items.append(v)
a = Box(); b = Box()
a.put(1); b.put("s")
print(a.items, b.items)
```

- **Default:** prints `[1] ['s']`, as CPython does.
- **With the flag:** `expression has mixed basic types: (int64 str)`.

`Box.put` splits per argument type, so `self.items.append` is one closure
site in two contours. Sharing the closure puts both receivers in it, and the
argument comes from whichever contour makes the call, so `append` sees
{list A, list B} × {int, str} and writes both values into both lists.

The pairing between a bound method's receiver and its call's arguments
belongs to the CALL, in the caller's contour. A bound-method temporary is
not a data contour. It is half of one call, so the demand-splitting rule for
data contours does not apply to it. That rule still governs the closures
that are data: the escaping bound methods, lambdas and partials.

(Also found while trying it: `cs->defs` is a set-Vec, which has empty slots
once it holds more than one creation point, so `cs->defs[0]` is not "the
first def". Any code that indexes `defs[0]` on a CS that may have several
defs must skip empty slots.)

## Codegen already does the right thing

The C backend never builds these closures. For `cl1.py` above, `Box.put`'s
two clones emit

```c
_CG_f_5157_7/*list::append*/(t0, 1);
_CG_f_5157_25/*list::append*/(t0, _CG_String_n("s",1));
```

These are direct calls with the receiver first. The closure-building branch
(`cg.cc`, the period case writing `_CG_prim_closure`) is reached only when
the period result has a destination. ifa/184 already handles a closure that
is read only for its None check. So the closure CreationSet exists only
inside the analysis, which pays for it in matching on every contour.

## Proposed design (to agree before coding)

For a `P_prim_period` send whose result Var's every use is the callee
(`rvals[0]`) of a non-primitive send, mint no closure CreationSet. At the
call, dispatch to the method directly, in the caller's contour, with the
receiver prepended: the argument vector `partial_application` builds today
from `cs->vars`, built from the period's own operands instead.

Questions the design must answer:

1. **What carries the callee to the call.** Today the call reads the
   closure from the period's result AVar. Options:
   - (a) keep a single, contour-independent "bound method of site S"
     marker type in the result and resolve receiver and method at the call
     from the period PNode's operands in the calling ES;
   - (b) lower `x.f(args)` before FA into one send (`P_prim_period`'s
     operands plus the args), the way `operator` sends are.

   (b) changes IF1 for every method call. (a) keeps IF1 and changes
   `application` / `partial_application`.
2. **The keyword-name offset.** `partial_application` aligns names using
   `cs->vars.n`. A direct dispatch has the same layout, `[fun, self,
   args...]`, so the offset is 2 for a bound method.
3. **The None check and the unset-attribute raise** (`may_unset`, issues/219,
   ifa/184) stay on the period node and are unaffected.
4. **Escaping bound methods keep the closure path**, and so get one CS per
   site × contour as now. Whether they should join their split parent and
   be split on demand is a separate question with 5 instances here.
5. **Codegen** takes a call's targets from `Fun::calls`, which clone.cc
   (`clone.cc:2381`) fills from the AEdges of each call PNode, and
   `get_target_fun_core` only reads that map. It does not read the
   closure's type. A direct dispatch that creates AEdges on the same call
   PNode therefore keeps direct calls working unchanged. Still to read: the
   polymorphic paths (`method_receiver_type`, `poly_dispatch_*`), which
   take the receiver from the call's operands and may reach it through the
   closure Var.

## Verification plan

- `make test` on both backends, with no change in any golden except ones
  this explains.
- `PYC_DBG_MINTCLASS` on shedskin: `bound_called` goes to 0, and pass 74's
  flow either converges or shows the next cost.
- `./corpus_sweep.sh -m check`, alone, after `make`. Expect fewer
  CreationSets and less compile time, with no verdict change.

## Temporary code to remove

`PYC_CLOSUREPARENT` and `PYC_DBG_MINTCLASS` were deleted on 2026-12-20
(issues/196's cleanup), as were this issue's temporary probes
(`PYC_DBG_BOUNDAPP`, `APPLINE`, `VARTYPE`, `SLOTLIVE`, `INLCLO`). What
remains is `PYC_BOUNDSITE` itself.

## Plan for option (a) (2026-12-16, read but not yet coded)

### What exists today

- IF1 for `x.f(a)` is two sends: `t = (operator x . f)` with
  `partial = Partial_OK` (`python_ifa_build_if1.cc`, `call_method_v` and
  the PY_power path), then `t(a)`.
- The period prim (`fa_prims.cc:299`) computes the bound pairs in two
  branches:
  - a function-valued member `iv` of a receiver CS (a method stored on the
    prototype, a capturing def, a classmethod on a class value) →
    `make_period_closure(result, iv, [obj])`;
  - selector dispatch over the receivers that hold no data of that name →
    `make_period_closure(result, selector, [recv])`, where `recv` is `obj`
    or the filtered temporary `tvals[2]`.

  Each call creates one closure CS per *(site × contour)* with
  `vars = [fun, recv]`.
- The call `t(a)` reaches `application` → `partial_application`, which
  dispatches `all_applications(p, es, vars[0], [vars[1..], a...], names, 1,
  partial, def /*visibility point*/)`.
- **Five analysis sites read the bound receiver out of the closure** at a
  call, all with the same loop
  (`for c in callee->out: if c->sym == sym_closure: for bv in c->vars`):
  `fa.cc` ~6301 (hoist exemption), ~11124 and ~11196 (receiver split
  stages), ~12293, and ~13054 (class-union backtrack). One more, ~9023,
  steps through a closure CS in the call-match walk.
- **Codegen reads the receiver from the closure's record type.**
  `write_send_arg` (`cg.cc:2150`) does `closure_fun_type(v0)` and emits
  argument i < `clo->has.n` as a field of the closure. A later
  simplification turns that into the direct `append(t0, 1)` seen above.
  The LLVM backend has the same path (`llvm.cc`, `is_closure_var`).
  `remove_unused_closures` (`fa.cc` ~15884) strips closures that were never
  fully applied.

### The change

1. **One helper, `period_bindings(PNode *pp, EntrySet *es, Vec<pair<AVar*,
   AVar*>> &out)`**, holding the period prim's existing binding logic
   (both branches, the class-value/prototype case, `has_meta_method`, the
   bare-function rule, the data/dispatch filter). The period prim calls it
   in place of its two `make_period_closure` loops, so the logic lives in
   one place.
2. **Classify the site once** (a property of IF1, not of types): the period
   result Var has `uses.n > 0`, and every use is `rvals[0]` of a
   non-primitive send in the same Fun. Cache it on the PNode.
3. **For a called-only site, mint no per-contour closure.** The period
   instead puts into its result one contour-independent marker CS per site
   (`sym_closure`, `defs` = the site, `vars` empty, a flag
   `bound_site = pp`), created once and kept across passes like a
   constant. The None check, the `may_unset` raise (issues/219, ifa/184)
   and the data-valued part of the result flow exactly as now.
4. **`application`**: a marker CS calls `bound_application(p, es, pp,
   args, names, partial)`. That runs `period_bindings(pp, es)` in the
   CALLING contour (the same ES as the period, since the temporary is local
   and every use is in the same Fun), and for each pair runs
   `all_applications(p, es, fun, [recv, args...], n, 1, partial, pp,
   closures)`. The names follow today's layout: `n[0..1] =
   pp->code->names` when `pp->rvals.n == 2`, otherwise empty, and call
   keyword i goes to slot `2 + i - 1`. That is `partial_application` with
   `cs->vars.n == 2`. The receiver gets `arg_of_send.add(result)`, as the
   closure vars do now.
5. **The five receiver-reading sites** call one helper,
   `bound_receivers(PNode *call, EntrySet *es, Vec<AVar*> &out)`: closure
   vars as today, plus, for a marker, the receivers from
   `period_bindings`. The call-match walk (~9023) gets the same
   treatment.
6. **Codegen (both backends):** when the callee Var's type is the marker's
   (a closure type with no fields), take the bound receiver from the
   period node (`n->rvals[0]->def`, its receiver operand, or the filtered
   `tvals[2]` when the selector branch filtered) instead of from the
   closure record, and number the remaining arguments the same way. The
   period node itself emits nothing for a marker (ifa/184's "no
   destination" path already covers that shape). `remove_unused_closures`
   must leave markers alone or treat them as used once
   `bound_application` succeeds.
7. **Escaping bound methods, lambdas and partials are unchanged.**

### Risks to check first

- **The filtered receiver.** The selector branch dispatches on `tvals[2]`
  when some receivers are data-only. Codegen must read the same Var the
  analysis dispatched on, or a data-only receiver reaches the method.
- **Sites whose temporary feeds a phi.** `x.f if c else y.g`, or a
  conditional method value, has a use that is not a callee, so it stays a
  closure. The classification in step 2 must be exact, not "mostly called".
- **Recursion through a closure** (`CLOSURE_RECURSION` in
  `partial_application`) cannot happen through a marker, because a marker
  never captures a closure. The `closures` set is passed through as is.
- **ifa/101's measurement that the splitter never partitions on closures**
  still holds, and the receiver-split stages still see the receiver
  through step 5.

### Order of work

1. Step 1 alone (refactor the period prim into `period_bindings`, behaviour
   unchanged), then `make test`.
2. Steps 2–5 behind a temporary flag, checked with `make test` on the C
   backend.
3. Step 6, then `make test` on both backends.
4. `PYC_DBG_MINTCLASS` on shedskin (`bound_called` → 0) and the corpus
   check sweep.
5. Default on and delete the flag (`PYC_CLOSUREPARENT` is already gone).

## Step 2 as built (2026-12-16, behind `PYC_BOUNDSITE=1`)

Step 1 (the `period_bindings` refactor) landed as planned, with no change in
behaviour: the suite matched on both backends.

Step 2 differs from the plan in four places, each found by a failing test:

- **The call dispatches once, on per-contour temporaries.** It does not
  recompute the pairs. The period prim unions every accepted pair's function
  and receiver into `pp->tvals[0]` / `pp->tvals[1]` (`flow_bound_pair`), the
  same temporaries `make_closure_var` already flows a closure's fields
  through. The call (`bound_application`) runs one `all_applications` on
  them, exactly as `partial_application` runs on `vars[0]` / `vars[1]`. The
  first version dispatched each pair separately. For an ordinary method the
  pairs are (selector, recv) and (the instance's method slot, recv), and
  dispatching the slot pair alone typed the method's selector formal as the
  function, so codegen stopped recognising it as a method send (`cannot
  resolve the call to 'val'` on every polymorphic test). A closure's
  `vars[0]` is the union, and so is `tvals[0]`.
- **The receiver temporary takes the receiver's `aspect`.** `Base.f(self)`
  (issue 027) and `super()` mark the receiver Sym with `aspect` so the
  matcher dispatches statically as Base. A closure keeps the receiver's own
  Var, and so its aspect. A fresh temporary lost it, `A.__init__(self)`
  inside `C.__init__` dispatched to `C.__init__`, and `A.__init__` never
  ran.
- **The BOXING scan includes the receiver temporaries.** A closure's
  receiver field was checked as a CreationSet member. The temporary has no
  uses, so `is_only_used_by_phy_or_phi` skipped it as plumbing.
- **Codegen needed only the inliner.** `INLINE_CLOSURE` (inline.cc) already
  rewrites every `t(args)` whose closure is created at the previous node
  into the direct `[sel, recv, args]` send, unconditionally. Accepting the
  marker's field-less closure type in `is_closure_call` was the whole
  change. The marker also goes into the result AVar's `cs_map`, so clone
  derives `PNode::creates` from it as for a closure.

`bound_receivers` replaces the five copies of the closure-receiver loop. The
call-match walk (`fa.cc` ~9023) is not converted yet.

### Suite, C backend, flag on

660 passed, 20 failed. 8 are the CPython 3.13 failures that also fail at
HEAD. The other 12:

| tests | what changed | verdict |
|---|---|---|
| `functools_cache` | refused: `'x' has mixed basic types: (int64 str)` in `fib` | **real precision loss**, below |
| `const_bytes_truthiness_or`, `exception_hierarchy_base`, `nil_receiver_method_send`, `splitter_mark_type` | `CALLS: direct=` drops (86 → 48 on one) | improvement: unused builtin classes' prototype initializers (`SystemExit::___init___` and 36 more) are no longer kept alive by a closure. Same output, 2611 → 2238 lines of C |
| `branch_merged_scalar_union`, `container_scalar_union_add`, `field_and_method_one_name`, `scalar_object_union_refused`, `strict_rejects_numeric_boxing` | the receiver-union error is reported at the method lookup's column instead of the call's, without the closure's "called from" line | same error, same line; golden text only |
| `builtins_batch`, `numeric_unification` | the widening warning counts one fewer widened expression | the closure's receiver field was a synthetic expression |

### functools_cache: a separation the closures were making structurally

Five `lru_cache` wrappers (`fib`, `fact`, `dbl`, `sq`, `join2`) come from one
creation site, and `fib`'s `int` meets `join2`'s `str` in the wrapper's
`_cache` dict (`cache[args] = v`). In the default path, each `__call__`
contour's bound-method closures are distinct CreationSets, so they are
distinct types at whatever formal they reach, and some type-driven split
separates the wrappers as a side effect. With one marker per site, that
structural difference is gone and no demand does the separating. This is
the case AGENTS.md describes, a structural split masking a missing demand,
and it has to be found and fixed through its confluence, not by putting the
closures back.

**Traced (2026-12-16):** the wrappers ARE separated, and so are their dicts
and lists. The merge is a single `list.append` contour shared by both
dicts' `self._vals.append(value)` calls. `append` returns its receiver, so
the shared contour keeps both lists in both dicts' `_vals` at every
fixpoint. A two-function version (`sq` and `join2`) is refused at HEAD with
no flags, so the defect predates this issue. Filed as
[222](222-FA-a-union-sustained-by-a-shared-contour-that-returns-its-receiver.md).

## Effect on the ast deepcopy repros (2026-12-19)

On [issues/226](../../issues/226-a-constants-value-over-the-whole-ast-walk.md)'s
deepcopy repros (with the late-CreationSet routing recorded in
[issues/196](../../issues/196-compiling-shedskin-with-pyc.md)), the flag
helps clearly. `d.py` goes from 4 errors at pass 53 to none at pass 28,
and its binary runs. `t.py` goes from 25 errors and 45 violations at pass
49 to 16 and 24 at pass 33. Before the routing, `t.py` under the flag had
270 errors. The default path's per-contour closures are one more
CreationSet per `__deepcopy__` split for the partitions to place. This is
evidence for making the design the default, once `functools_cache`'s
merge (222) is fixed.
