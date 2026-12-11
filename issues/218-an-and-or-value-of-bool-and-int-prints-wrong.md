# 218 — the value of an `and` / `or` over `bool` and `int` prints wrong

**Status: open.** Filed 2026-12-10, found while fixing
[closed/216](closed/216-FA-a-short-circuit-operand-does-not-narrow-a-module-global.md).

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

## What is known

The `and`'s value holds `{bool, int64}`. The permissive numeric coercion
widens it to `int`, so the C backend prints `False` as `0`: a deviation
the coercion is allowed under `--permissive` (where it should warn), and
`--strict` correctly refuses it. On LLVM the `int` arm itself is wrong:
`5` prints `-1`, which looks like the value passing through an `i1` and
being sign-extended back. That is a wrong answer in every mode.

## Next

Find where LLVM narrows the coerced value to `i1`. Then check that the
permissive path warns when it prints `0` for `False`.
