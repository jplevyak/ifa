# 216 — the right operand of `or` / `and` does not narrow a module global

**Status: open.** Filed 2026-12-10, from
[issues/048](../../issues/closed/048-none-int-field-pair-runtime-abort.md)'s exact
`{None, S}`.

## Repro

```python
best = None
for x in [4, 0, 9]:
    if best is None or x < best:
        best = x
print(best)                 # CPython: 0
```

```
glob.py:3:37: error: illegal primitive argument type 'x' illegal: __pyc_None_type__
```

The same code inside a function compiles and prints 0 on both backends
and under `--strict`.

## Cause

[closed/177](closed/177-FA-narrowing-does-not-reach-a-module-global.md)'s guard
reuse (`guard_reuse_begin` in `python_ifa_build_if1.cc`) lets the reads in
an `if`'s TRUE branch reuse the guard's own load of a module variable, so
FA narrows them. The right operand of `or` runs on the guard's FALSE edge,
and of `and` on its TRUE edge. Both are dominated by the left operand's
load, but they load the cell again and read the unnarrowed `{None, int}`.

`x < best` then takes `None` as an operand of `int.__lt__`. Before 048
the union itself was refused, so the gap was hidden.

## Fix

Extend the reuse to the right operand of a short-circuit `or` / `and`
whose left operand is the guard. The conditions are 177's: the left load
runs unconditionally, no function declares the variable `global`, and
nothing in the expression stores it. The narrowing edge is false for
`or` and true for `and`. A store in the `if`'s body after the condition
does not matter, because the operand has been evaluated by then.

## Verification

The repro prints `0` on both backends and under `--strict`. Add it to
`tests/` beside `optional_scalar.py`, whose `lowest` covers the function
case.
