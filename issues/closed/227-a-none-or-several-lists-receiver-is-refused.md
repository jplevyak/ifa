# 227 — Codegen: a method call on None or one of several lists is refused

**Status:** closed 2026-12-23, the day it was filed, from
[pyc issues/207](../../../issues/207-core-library-batch.md) (csv).

## Symptom

`print(x)` with `x` None, `["x"]` or `list("ab")` did not compile: "no arm for
receiver type(s) list". Both backends.

## Root cause

A Var that holds several list CreationSets is typed as ONE list Sym minted for
it (`concretize_var_list_type`, clone.cc). `poly_dispatch_coverage` compared
the members of the direct candidate's `self` type with the members of the
receiver's union by symbol, so it found the minted Sym on one side and the two
original lists on the other, and reported both as uncovered. The dispatch
itself was right.

## Fix

`poly_dispatch_coverage` also counts the CreationSets the analysis says reach
the candidate's formal. `tests/none_or_two_lists_dispatch.py`.
