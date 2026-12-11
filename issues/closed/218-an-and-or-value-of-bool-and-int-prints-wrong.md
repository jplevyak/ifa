# 218 — the value of an `and` / `or` over `bool` and `int` prints wrong

**Status: closed 2026-12-10.** Filed the same day, found while fixing
[216](216-FA-a-short-circuit-operand-does-not-narrow-a-module-global.md).

## Repro

```python
def f(n):
    return None if n < 0 else n
g = f(4)
print(g is not None and g + 1)   # CPython: 5
h = f(-1)
print(h is not None and h + 1)   # CPython: False
```

| | output |
| --- | --- |
| CPython | `5`, `False` |
| C | `5`, `0` |
| LLVM (`-b`) | `-1`, `0` |
| `--strict` | `error: expression has mixed basic types:( bool int64 )` |

The same with `PYC_GUARDREUSE=0`, so 216's reuse is not involved.

## What it was

C was right. The permissive coercion widens the `and`'s value to `int64`,
and pyc already warns at both lines ("an expression holds both bool and
int; widened to int64 ... refused under --strict"). C declares each SSU
name with its own type and converts on assignment, so `False` prints as
`0`. That is the flagged deviation, and `--strict` refuses it.

LLVM was wrong in three ways, all from one cause. The SSU names that a
phi joins share one alloca (`cg_emit_llvm.cc`, Pass B), and the alloca
took ONE member's type: the first phi target's, or the first
`{None, S}`'s.
- The `and` moves its bool left operand and its int right operand into
  one class. The slot was `i1`, so `5` was truncated and sign-extended
  back as `-1`.
- `(g or 0) or 2.5` joins `{None, int}` and `{None, float}` members. The
  slot was `{i64, i8}`, so `2.5` was stored as `{2, 0}` and printed `2.0`.
- No conversion existed between `{None, S}` and `{None, U}`, so a value
  crossing between them kept its bits. A float's bits read as an int gave
  `4.6e18`. C had the same gap as a compile error: there was no cast from
  `_CG_opt<int64>` to `_CG_opt<float64>`.

## Fix

- The slot takes the widest numeric member (float over int, a wider int
  over a narrower one). A class with a `{None, S}` member compares by `S`
  and stays `{None, S}`.
- A member narrower than its slot converts on read, as C's assignment
  does: to `bool` by `!= 0`, otherwise `slot_store_cast`, and
  `{None, U}` to `{None, S}` through `nil_scalar_adapt`.
- `nil_scalar_adapt` converts `{None, S}` to `{None, U}`: the flag as it
  is, the value cast. `_CG_opt` gained the matching explicit converting
  constructor (`pyc_c_runtime.h`).

`tests/and_or_mixed_numeric_value.py` covers `{bool, int}`,
`{bool, float}` and `{None, int}` / `{None, float}`, with prints that are
CPython-identical. It matches CPython on both backends, and `--strict`
refuses it.
