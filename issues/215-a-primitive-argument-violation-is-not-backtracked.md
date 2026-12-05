# 215 — a primitive-argument violation is not backtracked to the merged CreationSet that supplies its type

**Status:** open. Filed 2026-12-04, found building issues/218 phase 1.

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
