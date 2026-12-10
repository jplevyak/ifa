# 118 — `{bool, None}` has no representation

**Status: closed 2026-12-10**, by
[issues/048](../../../issues/closed/048-none-int-field-pair-runtime-abort.md)'s exact
`{None, S}`. The original title ("the last two corpus compile failures:
union-field width, and polymorphic field offsets") is obsolete; `go`'s
offset half was an inference imprecision fixed by 124. History:
`git show 3f36072b:ifa/issues/118-union-field-representation-and-polymorphic-field-offset.md`.

## Fixture

`tests/bool_or_none_fallthrough.py`, 7 lines, reduced from chess:

```python
def f(xs):
    for k in xs:
        if k:
            return False
    # falls off the end -> None
print(f([0, 1]))            # CPython: False
```

It used to fail with `mismatched field sizes: class 'closure' field
'<anon>' mixes 1- and 8-byte members`.

## What the union is

A genuine CPython union with no split that separates it, so a
REPRESENTATION question (AGENTS.md's third category).

## What fixed it

The fix this issue proposed was a tri-state byte for `bool` (a spare code
for None), with `{None, int64}` refused. What landed is more general and
exact for every numeric `S`, not only one with spare codes. `{None, S}` is
`S` beside a None flag: `_CG_opt<S>` in C (`pyc_c_runtime.h`) and `{S,
i8}` in LLVM. The flag costs a second word for an int64 and a byte for a
bool. The representation oracle names it `CGRepr::NIL_SCALAR`
(`cg_nil_scalar`, `ATypeRepr::nil_scalar`). `determine_layouts` sizes the
member from it, which was the wall here, and FA no longer counts the union
as a demand or a BOXING violation.

`PYC_WIDEN_UNION_FIELD`, the lever measured insufficient (it passed the
layout check and produced 18 C errors), is deleted.

## Verification

The fixture prints `False` on both backends and under `--strict`, and its
`.known_issue` is gone. `tests/optional_scalar.py` covers a fall-through
`None` beside `bool`, `int` and `float`.
