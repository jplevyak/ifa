# 235 — two dict subclasses with different key types are refused

**Status:** open. Found 2026-12-26 while testing
[issues/269](../../issues/closed/269-builtin-classes-as-function-values.md). A refusal.

## Symptom

```python
class D(dict):
    def total(self): return sum(self.values())
d = D([(1, 2)])
print(d.total())
class D2(dict):
    def __init__(self, a, b):
        self.a = a
        self["k"] = b
x = D2(1, 2)
print(x["k"])
```

`'value' has mixed basic types:( int64 str )`, reported at the first class. The int keys of `D` and
the str key of `D2` meet in one contour. Either class alone compiles.

## Root cause

Not looked for yet. Find the CreationSet the two key lists share (IFA_DBG_CSVARS) before changing
anything.

## Verification

The program prints 2 and 2 on both backends.
