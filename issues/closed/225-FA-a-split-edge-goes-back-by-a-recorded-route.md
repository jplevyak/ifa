# 225 — FA: a split edge goes back by a recorded back-edge route

**Status:** closed 2026-12-22, the day it was filed from
[pyc issues/207](../../../issues/207-core-library-batch.md).

## Symptom

Giving `enumerate` CPython's second parameter (`start=0`) stopped
`shedskin_examples/plcfrs` compiling: "cannot resolve the call to '__eq__'
(candidates: ChartItem.__eq__, ChartItem.__eq__)". Padding the prelude with N
inert classes, it failed at N = 0..3 and compiled at N = 4..7.

**The first diagnosis was wrong.** This was filed as "a call that omits a
default is not split through its wrapper", because passing the 0 explicitly
fixed it. At N = 0 and N = 4 the wrapper and `enumerate` have the same six
contours with the same partitions. The parameter only moved the ids.

## Root cause

Contours, edges and CreationSets are identical at N = 0 and N = 4 through
pass 5. That pass splits `dict.__getitem__` (es 1139) by its key and makes
one group of two edges. At N = 4 both reach the new contour. At N = 0 the
edge from `dict.__eq__` goes to es 921, then from 921 back to 1139, in that
pass and in each of the next ones, so the split does not take effect and the
key channel keeps `{ChartItem, Edge, Entry, int}`.

Two defects:

1. **The route is taken without looking at the types.** `check_split` binds
   an edge by `pending_es_backedge_map` ("recursion follows its split-off
   caller"). When a split is detaching the edge, only the contour it leaves
   was vetoed. With 921 and 1139 both recorded, each hands it to the other.
   Now a route is taken during a split only if the edge's types match that
   contour's.
2. **What is recorded depended on hash order.** `mark_es_backedges` walked
   `out_edges`, a hash set, and which edge of a cycle is the back edge depends
   on the visit order. Now in id order, as is `mark_es_cs_backedges`.

| plcfrs, N = 0..7 | fails |
| --- | --- |
| neither | 4 of 8 |
| id order only | 8 of 8 |
| route check only | 0 of 8 |
| both (landed) | 0 of 8 |

The frontend workaround in `build_builtin_call_pyda`, which passed
`enumerate`'s 0, is deleted. plcfrs in the corpus sweep is the regression
test: without the route check it does not compile.

## Seen and not changed

The CreationSet backtrack (`csbacktrack_enabled`) lets the first candidate to
reach an upstream CreationSet, in hash order, decide whether it carries a
demand. Carrying it from any of them changed nothing here (it never fired).

## Verification

Both suites 695/0, the other gates green, and a corpus `check` sweep
(`b277615b+84b94fe7`) with every verdict and warning count unchanged.
EntrySets +0.2% and CreationSets +0.2% over the corpus, nearly all in two
programs: linalg (+71 / +112) and sunfish (+5 / +279). plcfrs has 14 / 16
fewer.
