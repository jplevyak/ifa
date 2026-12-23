# 228 — Codegen: a method call whose targets return different C types gives wrong answers

**Status:** closed 2026-12-23, the day it was filed, from
[pyc issues/207](../../../issues/207-core-library-batch.md) (datetime's
`tzinfo`).

## Symptom

One class's method returns None, another's an int, float or bool. The program
compiled without a warning and printed wrong values, on both backends.

## Root cause

The site's type is the union of its targets', `{None, int64}`: a two-word
value. A method-slot call was made through a function pointer returning the
SITE's type, so a callee returning one int64 or one pointer was read from the
wrong registers. The direct and None arms cast each result by what the site
holds, not by what the callee returns.

## Fix

Each arm calls its target through the target's own return type and converts
the result from there: `result_cast` and `slot_ret_type` (cg.cc),
`store_result` (cg_emit_llvm.cc). The one-slot shortcut, one call for all
classes, needs the return types to agree as well.
`tests/none_or_scalar_dispatch_result.py`.
