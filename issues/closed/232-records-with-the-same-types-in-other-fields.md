# 232 — records that hold the same types in different fields stay one CreationSet

**Status:** closed 2026-12-26. Found by langwb (its MU-20) and fixed there; taken from langwb
`d7d8be13`.

## Symptom

```python
u = W(Box(T("a"), [1]))
v = W(Box([2], T("b")))
print(u.x.a.name(), v.x.b.name())   # illegal call argument type ... illegal: list
```

[231](231-FA-two-instances-with-swapped-list-types.md) keyed per channel too, but only over the
channels a demand names as mixed (numbers, tuples). Here both fields hold pointers.

## Cause

`split_css_by_defs` groups a CreationSet's creation points by the assign sets their content
reaches, and an assign set was a type, whatever field it was written to. `{a: T, b: list}` and
`{a: list, b: T}` are on the same two assign sets, so the demand on `Box` found one group.

## Fix

When no other key separates the creation points of a demanded CreationSet, a key by field is
tried: an assign set is then a type written to one field (`by_channel` in
`build_cs_flow_graph_over`). It says what the object holds, not where it was made, and never
acts without a demand. It acts on none of the 77
corpus programs. 231's own per-channel key now uses the same parameter.

The same patch adds `ifa_demand_content_separation`, a demand a front end can name. pyc does not
call it; it keeps the two copies of ifa together.

Not covered: fields that start as None and are written later
([233](../233-records-filled-in-after-construction.md)).

## Verification

`tests/records_same_types_other_fields`, `tests/records_same_types_other_fields_lists` and
`tests/records_three_fields_rotated` match CPython on both backends and under `--strict`. The
first two were refused before.
