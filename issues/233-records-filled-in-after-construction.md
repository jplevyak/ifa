# 233 — records whose fields are set after construction are not told apart by field

**Status:** open. Found 2026-12-26 with
[232](closed/232-records-with-the-same-types-in-other-fields.md). A refusal, not a wrong answer.

## Symptom

```python
class T:
    def name(self): return "t"
class Box:
    def __init__(self): self.a = None; self.b = None
p = Box(); q = Box()
p.a = T(); p.b = 5
q.a = 4; q.b = T()
print(p.a.name(), p.b + 1, q.a + 1, q.b.name())
```

`expression has no type`, then `illegal call argument type`. The field key of 232 does not
separate them. Why is not known yet: the first thing to find is which demand is recorded on
`Box`, and whether the two creation points reach the writes `p.a = ...` and `q.a = ...`.

## Verification

The program above matches CPython on both backends and under `--strict`.
