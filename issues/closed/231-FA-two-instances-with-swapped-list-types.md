# 231 — two instances whose two list fields hold swapped types share a contour

**Closed 2026-12-24.** Was a compile error, not a wrong answer. Found the same
day (pyc issues/240). Not a regression: release 0.3.0 refuses it too.

```python
class D:
    def __init__(self):
        self.ks = []
        self.vs = []
    def put(self, k, v):
        self.ks.append(k)
        self.vs.append(v)
    def get(self):
        return self.ks[0]
a = D()
a.put(1, "a")
b = D()
b.put("b", 1)
print(a.get(), b.get())     # CPython: 1 b
```

```
error: expression has mixed basic types:( int64 str )     return self.ks[0]
```

What it takes is the swap: `a` is `(int, str)` and `b` is `(str, int)`. Measured,
one change at a time:

| `a`, `b` | |
| --- | --- |
| `(int, str)`, `(str, int)` | refused |
| the same, appended from outside the class | refused |
| `(int, str)`, `(str, float)` | compiles |
| `(int, int)`, `(str, str)` | compiles |
| one list field, int and str | compiles |
| two unrelated classes in place of one | compiles |

It reached the library: `list(d.items())` of a `dict[int, str]` and of an
`OrderedDict[str, int]` in one program was refused.

## Cause

A demanded partition is keyed on the TYPES written to the mixed channel. Swapped,
both instances write an int and a str, so every key is on every path and the
partition finds one group. `split_owner_of_demanded` already keyed on (type,
member slot) for this, but only for an owner with two or more creation points.
Five places lacked it or its like, each reached once the one before was fixed:

1. an owner with ONE creation point, which is any class called twice from one
   place (both `D()` share `__new__`): the climb to its callers now falls back to
   (type, member slot) too;
2. a tuple or record with several mixed positions, `(int, str)` and `(str, int)`:
   route 4 falls back to (type, channel), `CHANNEL-KEY` in `IFA_DBG_CSDEFSPLIT`;
3. lists created in an `__init__` that a base and its subclass share (the hoist):
   `partition_own_self` splits it by the method's own class, which was done only
   for a single creation point. `self.ks = []; self.vs = []` is two;
4. a list of `(str, list)` and `(list, str)` carried no demand at all. Both are
   pointers, so the union is representable, and the call that cannot dispatch is one
   read further in, on what comes out of the tuples. A union of lists was already
   asked about its combined elements; `positions_demanded` asks a union of tuples
   about its combined positions, recursively;
5. two dict fields swapped: both cross `_vals` first, so the innermost slot is the
   same. When that key fails and an owner's owner was reached,
   `split_owner_of_demanded` walks again keyed on the whole chain (`fa._vals`).

Each is asked only when a demand exists, higher stages are idle and the type key
gave one group.

## Two rules the field-chain key needed

The first version of 5 passed every small program and hung
`tests/ast_deepcopy_walk_isinstance` on both backends.

- **A swap has a pair on each side that the other lacks.** The chain key put 77 callers
  of `__pyc_deepcopy__` in one part and 1 in another whose pairs were a subset of
  theirs: the same types through fewer fields. Peeling it off changed no field of the
  77, the next pass merged it back, and so on every second pass. Under a slot key,
  `split_es_by_call_site` keeps a subset with its superset.
- **It is asked last.** It is a second walk: 154 of them cost 23 s there and 5 split
  anything. Route 4 now defers it to a pass on which nothing else in it split; the
  analysis ends only on such a pass, so no demand is lost. That test's analysis went
  from 53 to 66 s, for one split and the three passes after it; `ast_bridge` and
  `ast_unparse` are unchanged.

`split_es_by_call_site` packs a caller's signature into 31 bits, and the graph above
had 72 keys, so later keys are not seen. No program is known to need them.

## Measured

120 random programs, a class with 2 or 3 container fields, some subclassed, 2 or 3
instances with the types shuffled, against CPython:

| | right | refused | differs, with the int-to-float warning |
| --- | --- | --- | --- |
| before | 64 | 52 | 4 |
| after 1 to 3 | 109 | 11 | 0 |
| after 4 and 5 | 120 | 0 | 0 |

With 480 more seeds, 600 of 600 match. Tests: `tests/swapped_list_types.py`,
`tests/swapped_list_types_subclass.py`, `tests/swapped_list_types_nested.py`.
