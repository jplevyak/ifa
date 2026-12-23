# 226 — FA: a keyword call tests each candidate at another candidate's position

**Status:** closed 2026-12-23, the day it was filed, from
[pyc issues/207](../../../issues/207-core-library-batch.md).

## Symptom

Adding `heapq.merge(*iterables, key=None, reverse=False)` to the library
stopped `heapq.nlargest(3, words, key=len)` compiling, though nothing called
`merge`: "illegal call argument type 'key' illegal: len". The call that failed
is `r.sort(key=key, reverse=reverse)` inside `sorted`. In a six-line
reduction, padding the program with N inert classes, it failed at 7 of
N = 0..15.

The library batch had met it as "`*rest` in `min`'s signature made unrelated
`key=` calls fail to match" and avoided it.

## Root cause

`Matcher::pattern_match_arg` filters the candidates at one actual position.
For a call with keywords, each candidate has its own map from that position
to one of its formals. The loop assigned the mapped position back to the loop's
input, `cp = to_formal(cp, m)`, so the second candidate mapped the FIRST one's
formal position, the third the second's, and so on. A candidate whose
position came out wrong was dropped, or kept, on another formal's type.

The candidates are a hash set, so ids decided the order, and it takes another
function with the same keyword names at other positions to show. That is why
an uncalled function could break a call. Each candidate now maps the actual's
own position.

It is not a splitting defect: `sort` had no contour in any pass, and the
violations differed from pass 0.

## Verification

`tests/keyword_call_candidates.py`; 0 of 16 paddings fail (7 before).
Every `make test` gate passes. Corpus `check__default__fdf27b91+81129c80`
against `d22051b3+54c2bdf0`: no verdict or warning count changed on 77
programs; EntrySets 37352 -> 37375, CreationSets 160759 -> 162188, this change
and the library batch together.
