# 222 — FA: a union kept alive by a shared contour that returns its receiver

**Opened 2026-12-16** while working on
[221](221-FA-an-immediately-called-bound-method-mints-a-closure-creation-set.md).
**Status: open. Fix implemented 2026-12-18 (`PYC_SELFSUPPORT`, below); the repro passes, shedskin not yet measured with it.** Pre-existing: it reproduces at HEAD
with no flags.

## Repro

```python
from functools import lru_cache

@lru_cache
def sq(x):
    return x * x
print(sq(4), sq(4), sq.cache_info())

@lru_cache()
def join2(a, b):
    return a + "-" + b
print(join2("x", "y"), join2("x", "y"), join2.cache_info())
```

pyc refuses it: `'value' has mixed basic types: (int64 str)` at
`pyc_lib/functools.py:56` (`cache[args] = v`), with 40 BOXING violations at
quiescence. `tests/functools_cache.py` contains this pair and passes at
HEAD only because its other cached functions change the trajectory. With
221's `PYC_BOUNDSITE=1` it stops passing.

## What is already separated, correctly

- The two `_lru_cache_wrapper`s come from two creation sites (bare
  `@lru_cache` → `lru_cache`, `@lru_cache()` →
  `_lru_cache_decorator.__call__`). CS_DEF_PARTITION splits them (#1766 with
  `sq`, #2050 with `join2`), and `__init__` and `__call__` each get one
  contour per wrapper.
- The `self._cache = {}` dicts are separate (#1767, #2065), and so are
  their `_keys` lists and their `_vals` lists (#2057, #2059, one creation
  point each, both at `functools.py:44`).

## The confluence: one `append` contour shared by both dicts

`dict.__setitem__` does `self._vals = self._vals.append(value)`, and
`list.append` returns `merge_in(self, self)`, that is, its receiver.
`PYC_DBG_FIELDSRC=1767,_vals,2059` (a temporary probe) walks back from dict
#1767's `_vals` to where list #2059 enters:

```
es172 (join2 wrapper's __init__)  prim_make  functools.py:44   list #2059 created
cs2065._vals                                                    dict #2065's field
es195 (dict.__setitem__, self = dict #2065)  self._vals          __pyc__.py:3790
es160 (list.append)  self -> merge_in -> tmp -> return           __pyc__.py:2393-2399
es194 (dict.__setitem__, self = dict #1767)  the call's result   __pyc__.py:3790
cs1767._vals                                                    dict #1767's field
```

The `append` call edges from es194 (dict #1767) and es195 (dict #2065) are
both bound to append contour es160. Its receiver formal therefore holds
{#2057, #2059}, its return does too, and each dict writes the return back
into its own `_vals`. Both fields hold both lists, every `append` from
either dict writes into both lists, and each list's element becomes
{int64, str}.

## Why nothing undoes it

**The union supports itself.** Once both edges are bound to es160, the
reset-to-bottom each pass doesn't help: each dict's `_vals` starts with its
own list, es160 receives both, returns both, and the fixpoint puts both
back. The edge bindings (`AEdge::to`) are DECISIONS and persist across
passes; the types they produce are the same every pass.

**TYPE_CONFL sees no distinction to split on.** At the fixpoint both edges
into es160 carry the same receiver type, {#2057, #2059}, because each
caller's receiver is the field the union fed. The difference between the
callers (dict #1767 vs #2065) is one step up, in the callers' own `self`,
and es160 never sees it.

**The ifa/152 backtrack goes the wrong way.** The demand (list #2057's
element is irrepresentable) has one creation point, so it backtracks, but
the walk follows the element's value flow back to the `value` arguments and
nominates list #2051 (13 times, to no effect). It never reaches the edge
binding that closes the cycle.

## What a fix has to do

Split es160 per in-edge, on the demand, so the cycle can't re-form:

- **Reason:** list #2057's or #2059's element is irrepresentable, and its
  content enters through es160.
- **Handle:** es160's two in-edges come from contours (es194, es195) whose
  receivers are different dicts.

Then each `append` call gets its own contour, the next pass re-derives from
bottom, and each `_vals` holds only its own list. This is AGENTS.md's "an
EntrySet is split so that a CreationSet split becomes possible", and the
refinement's test for using a caller as the handle: the demand decides
WHETHER, the edge only WHICH.

Not yet decided:

- **How to see the cycle.** The arguments are identical at the fixpoint, so
  the stage has to look past them. Either ask "is this formal's union
  supported only by this contour's own return?", or compare the callers'
  types one step up.
- **Where it belongs:** TYPE_CONFL, or the ifa/152 backtrack (follow the
  container edge from the list to the contour that returns it, not the
  element's value flow).

## The fix (2026-12-18): `split_self_supported_receiver`

`ifa/analysis/fa.cc`, default on, `PYC_SELFSUPPORT=0` disables it,
`IFA_DBG_SELFSUPPORT=1` logs each split (`=2` also each edge's key). It
runs in route 4's one-creation-point branch, after the owner backtrack
(`split_owner_of_demanded`) declines:

- **Demand (whether):** a CreationSet `I` with one creation point has an
  irrepresentable element. (The first version also took any demanded `I`.
  On shedskin with 128 GB that fired 100-210 times a pass on fresh
  CreationSets whose element was representable, added about 1,000
  CreationSets a pass and never converged, issues/196; restricted
  2026-12-19, and the repro still splits once.)
- **Candidate contour E:** an EntrySet with two or more in-edges, one of
  whose positional formals holds `I` together with another CreationSet of
  `I`'s class.
- **Key per in-edge (which):** the CreationSets of that class whose
  creation points reach the edge's argument backward along value flow
  that does NOT enter E (`reach_defs_avoiding`). That is the argument's
  type with E's own return removed from the cycle: the least fixed point
  the reset-to-bottom would reach if the edges were not already bound
  together. It is a type, not a record of where the value came from.
- **Action:** if the edges' keys differ, split E by key
  (`apply_entry_set_split`, groups of edges; edges with the same key stay
  together, so it is not a per-caller fan). At most once per contour per
  pass: the edges move only when the next pass re-analyzes, and without
  the guard one contour was re-split once per demanded CreationSet (35 a
  pass on shedskin's es2040).

On the repro it fires once, at pass 9, on es160 (`append`): the edge from
es194 has key `{2055}`, the edge from es195 `{2057}`. Passes 7-8 still
show both lists in both keys, through other `append` contours (es211,
es212) that were still shared; they separate first. The program then
compiles and matches CPython. Test:
`tests/functools_lru_cache_two_wrappers.py`.

## Related

- [ifa/170](170-FA-contours-minted-on-transient-types-are-never-remerged.md):
  decisions taken on transient types are not revisited. This is that
  problem's other direction: a merge whose own result keeps it justified.
- issues/196's 2026-12 finding, "the post-split growth is a self-feeding
  list CreationSet", has the same shape on shedskin. **Checked 2026-12-18:
  it is this mechanism**, through `set.add`'s
  `self._items = self._items.append(item)`. At pass 45 the three widest
  irrepresentable lists are set and dict storage lists, and one set's
  `_items` field holds two of them, written back by the `set.add`
  contours (see 196's 2026-12-18 entry). So this issue is now on the
  critical path for compiling shedskin, not only for `functools`.
