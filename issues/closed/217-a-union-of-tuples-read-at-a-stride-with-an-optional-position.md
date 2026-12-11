# 217 — a union of tuples read at a stride, with a `{None, S}` position

**Status: closed 2026-12-10.** Filed the same day from
[issues/048](../../../issues/closed/048-none-int-field-pair-runtime-abort.md)'s exact
`{None, S}`.

## Repro

```python
ts = [("a", None), ("b", 3)]
for t in ts:
    print(t[1])             # CPython: None, 3
```

`tests/tuple_union_optional_position.py`, and shedskin's `error.py`
reduced: `tests/tuple_set_optional_fields.py`.

## Cause

The two literals are two tuple CreationSets, `(str, None)` and
`(str, int)`. Tuples are excluded from start-merged identity because a
position's type is part of a tuple's type. Each CreationSet laid out two
8-byte fields. `t` holds both, so `t[1]` is a read through the shared
`tuple.__getitem__`. That addressed the tuple as an array of the result
type, `{None, int}`, which is 16 bytes. Before 048 the result was refused;
after it, the read printed `3` for the `None`, which was then refused
(`cg_record_stride_read_refusal`) until this fix.

## Fix

- **Layout (clone, `unify_tuple_positions`).** Before
  `determine_layouts`, tuple CreationSets that share any AVar (a Var's,
  a field's or an element's) are grouped. A position whose union over its
  group is `{None, S}` is laid out as `{None, S}` in every member, both in
  the layout and in the struct member's type. This is a representation
  decision: no CreationSet is split or merged, and each keeps its types.
- **Read (`cg_union_record_field_plan`, both backends).** A constant-index
  read over a union of records that agree on width and alignment through
  the field, with one C type at the field or pointers only, is a field
  read at that offset. It is taken where the stride read would be refused.
  All-8-byte tuples keep the stride read, which is correct for them.
- **A `{None, S}` field read into a None destination** converts to null
  (`_CG_opt::operator void *`; `nil_scalar_adapt` in LLVM).

Two bugs on the way to `error.py`, fixed with it:

- `poly_dispatch_is_nil_receiver` asked whether *any* formal was None.
  `str.__eq__(self, x)` with `x` None was then a second None arm, and a set
  of `(int, Optional[str], str)` tuples was refused on C. This was there
  before 048. It now asks about `Sym::self`.
- `5 == y` with `y: {None, int}` was refused: `int.__eq__` guards with an
  `or` of isinstance tests, which does not narrow (025), so None reached
  the primitive. `int` and `float`'s `__eq__`/`__ne__` test `x is None`
  first.

## Not covered

- A tuple widened as a whole (its element is `{None, S}`, with a
  `{None, S}` position, so that a run-time index works), unioned with one
  that was not, still disagrees at its other positions. A stride read over
  the two is refused.
- Upstream `error.py`'s sort key, `x[2] if x[2] is not None else -1`,
  re-reads `x[2]`, and no narrowing reaches the second read
  (issues/196).

## Verification

Both fixtures print CPython's output on both backends and under
`--strict`.
