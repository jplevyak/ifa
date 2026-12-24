# 231 — two instances whose two list fields hold swapped types share a contour

**Open. A compile error, not a wrong answer. Found 2026-12-24 (pyc issues/240).**
Not a regression: release 0.3.0 refuses it too.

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

So the union of the two instances' lists is the same `{int, str}` for `ks` as for
`vs`. Not yet traced which stage finds one group where it needs two
(`IFA_DBG_CSDEFSPLIT=1 IFA_DBG_ELEMCONF=1`); [230](230-FA-two-save-lists-share-a-creation-set.md)
is another partition that finds one group, and may be the same defect.

It reaches the library: `list(d.items())` of a `dict[int, str]` and of an
`OrderedDict[str, int]` in one program is refused.
