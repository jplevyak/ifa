# 215 — a primitive-argument violation is not backtracked to the merged CreationSet that supplies its type

**Status:** closed 2026-12-04. Filed the same day, found building
[issues/218](../../../issues/218-list-index-bounds-check-without-the-cost.md)
phase 1. Fixed as planned: a type violation now starts ifa/152's backtrack
(Resolution, below). The residual, switching `__list_iter__.__next__` to an
unchecked read, is issues/218's.

## Symptom

`tests/bytes_from_list.py` compiles today. Change `__list_iter__.__next__`
(`__pyc__/04_sequence.py`) to read through a separate list method that is
the same primitive as `__getitem__`:

```python
  def __next__(self):
    ...
    return self.thelist.__pyc_getitem_in_range__(self.position-1)

class list:
  def __pyc_getitem_in_range__(self, key):
    return __pyc_primitive__(__pyc_symbol__("index_object"), self, key)
```

and it stops typing:

```
bytes_from_list.py:15:30: error: illegal primitive argument type 'x' illegal: str
    print(bytes([]))
```

## What happens

`bytes([])` reaches `list.__pyc_tobytes__`, whose `for v in self: chunk =
chunk + chr(v)` iterates the empty list. Start-merged identity
(`PYC_CSDCPA1=2`) puts that `[]` in one CreationSet with `parts = []` in
the same function, whose element is `{str}`. So `v` is `str`, and
`chr`'s primitive refuses it.

The merged CreationSet has several creation points, and one of them
(`parts = []`) supplies the offending `str`. That is exactly ifa/152's
case. But ifa/152's backtrack starts only from CreationSets already
nominated as candidates (confluence, field, dispatch or member demand,
or an irrepresentable element). A PRIMITIVE_ARGUMENT violation nominates
none, and the merged CreationSet's own element, `{str}`, is
representable, so it is never a candidate either. Nothing reaches it.

At HEAD the program compiles by coincidence. With the iterator reading
through `__getitem__`, the merged CreationSet also takes in the ints of
`[7] * 300` (`DEMAND-ADDED defs=7` under `IFA_DBG_CSDEFSPLIT=1`), its
element is `{int, str}`, which is irrepresentable, and route 4
(`CS_DEF_PART`) partitions it.

## Plan

Seed ifa/152's backward walk from type violations too, with ifa/152's own
rule: the wanted types are the violation's offending type, and the walk
nominates the nearest CreationSet with two or more live creation points
that supplies one of them. The demand (the violation) decides whether to
split; the walk only names which CreationSet.

**Stop condition:** with the repro above, `IFA_DBG_CSDEFSPLIT=1` must show
the merged list CreationSet nominated and partitioned, and
bytes_from_list must type. If it is nominated and route 4 cannot separate
`[]` from `parts = []`, the gap is in the partition key, not the
backtrack; say so here before changing anything else.

## Verification

The repro types; `make test` green; a corpus `check` sweep with every
verdict unchanged and the contour counts reported.

## Resolution (2026-12-04)

Built as planned, in the ifa/152 block of the CS_DEF_PARTITION stage
(fa.cc, after the `declining` walk). Each type violation with an offending
type (`ATypeViolation::type`, what the operation refused) seeds a
backward walk from its AVar. The walk nominates the nearest CreationSet
with two or more live creation points whose content (`cs_content_avars_both`)
supplies one of those types, and does not walk past it. The nominee is
added as a candidate and marked demanded: the violation decides whether to
split, the walk only which CreationSet. It runs when `higher_stages_idle`
holds, as the violation reach above it does, because early passes carry
thousands of transient violations.

**Stop condition met.** With the repro's iterator change,
`IFA_DBG_CSDEFSPLIT=1` shows the merged list (`cs=1421`, 11 live creation
points) `VIOLATION-BACKTRACKED` from the `chr` argument, then partitioned
(`KEY sets=1 defs=11 groups=2`). bytes_from_list types and prints
`b'ABC'`, `b''`, `300`.

**A repro that needs no library change**,
`tests/violation_backtracks_to_merged_list.py`: an `encode(xs)` with
`parts = []` filled with a str, called as `encode([])`. The two `[]` share
one CreationSet, `chr(v)` sees str, and the program failed at HEAD with
the same `illegal primitive argument type ... str`. It passes now on both
backends and under `--strict`.

**Verification.** `make test` green (622/0 on both backends, all 18 IR
phases; run before the new fixture was added, which passes alone on both
backends). Corpus `check` sweep `check__default__6c1bfc55+73431b23`: every
column identical to the previous tree for all 77 programs (verdicts,
warnings, EntrySets, CreationSets, shapes). The new walk changes nothing
the corpus compiles. Compile wall 1276 -> 1297 s (othello3 250 -> 251 s).
The run wall moved 1262 -> 1340 s with identical contours, so that is
machine load, not this change.
