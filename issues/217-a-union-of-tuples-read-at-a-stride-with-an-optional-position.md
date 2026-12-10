# 217 — a union of tuples read at a stride, with a `{None, S}` position

**Status: open; refused.** Filed 2026-12-10, from
[issues/048](../../issues/closed/048-none-int-field-pair-runtime-abort.md)'s exact
`{None, S}`.

## Repro

```python
ts = [("a", None), ("b", 3)]
for t in ts:
    print(t[1])             # CPython: None, 3
```

```
codegen: a tuple read at a run-time position whose fields differ in width: ...
```

## Cause

The two literals are two tuple CreationSets, `(str, None)` and
`(str, int)`. Tuples are excluded from start-merged identity because a
position's type is part of a tuple's type. Each CreationSet lays out two
8-byte fields. `t` holds both, so `t[1]` is a read through the shared
`tuple.__getitem__`. That addresses the tuple as an array of the result
type, `{None, int}`, which is 16 bytes, and so finds nothing at the right
offset.

Before 048 the result `{None, int}` was refused, and that refusal hid
this. With the representation in place, the read compiled and printed `3`
for the `None`. `cg_record_stride_read_refusal` (both backends) restores
the refusal at exactly this read: any stride read where a `{None, S}` makes
the field widths differ.

A single tuple type is not affected. When its element (the union of its
positions) is `{None, S}`, clone lays every `S`, `None` and `{None, S}`
position out as `{None, S}` (`compute_member_types`, the same rule as for a
list literal), so a run-time index reads at the right stride
(`tests/optional_scalar.py`'s `(5, ln, 9)`).

## Fix

Two parts:

- **The representation.** Tuple CreationSets that reach one read must
  agree on each position's representation. Clone can join the tuple
  CreationSets that share an AVar and lay out position `i` as `{None, S}`
  in all of them when the union at `i` is `{None, S}`. This is a layout
  decision (AGENTS.md's third category), not a split or a merge.
- **The read.** Over a union of same-layout records, a constant-index
  read should be a field read at the common offset, as it already is for
  one record, not the shared stride read. All-8-byte tuples have been
  getting a correct answer from the stride read by coincidence.

## Verification

The repro prints CPython's `None`, `3` on both backends and under
`--strict`, with no refusal.
