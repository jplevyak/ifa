# 231 — two instances whose two list fields hold swapped types share a contour

**Open for one case, a string swapped with a list; the rest fixed 2026-12-24.** A
compile error, not a wrong answer. Found 2026-12-24 (pyc issues/240). Not a
regression: release 0.3.0 refuses it too.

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
Three places lacked it, each reached once the one before was fixed:

1. an owner with ONE creation point, which is any class called twice from one
   place (both `D()` share `__new__`): the climb to its callers now falls back to
   (type, member slot) too;
2. a tuple or record with several mixed positions, `(int, str)` and `(str, int)`:
   route 4 falls back to (type, channel), `CHANNEL-KEY` in `IFA_DBG_CSDEFSPLIT`;
3. lists created in an `__init__` that a base and its subclass share (the hoist):
   `partition_own_self` splits it by the method's own class, which was done only
   for a single creation point. `self.ks = []; self.vs = []` is two.

Each is asked only when a demand exists, higher stages are idle and the type key
gave one group.

## Measured

120 random programs, a class with 2 or 3 container fields, some subclassed, 2 or 3
instances with the types shuffled, against CPython:

| | right | refused | differs, with the int-to-float warning |
| --- | --- | --- | --- |
| before | 64 | 52 | 4 |
| now | 109 | 11 | 0 |

No program that worked before fails now. Tests: `tests/swapped_list_types.py`,
`tests/swapped_list_types_subclass.py`.

## What is left

All 11 swap a `str` with a `list`:

```python
a.put("a", [7])
b.put([7], "a")
print(a.rows(), b.rows())
```

```
cannot resolve the call to '__repr__' (candidates: __pyc_any_type__.__repr__, str.__repr__)
```

Of the 48 programs with such a swap 37 compile. Both are pointers, so the union is
representable and the demand is the dispatch on it. Not traced further.
