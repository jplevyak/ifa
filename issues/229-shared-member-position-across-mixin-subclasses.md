# 229 — two subclasses with different bases are refused for a member at a shared position

**Open. A compile error, not a wrong answer. Found 2026-12-23 (issues/207).**

```python
class Base:
    def __init__(self, n):
        self.n = n
        print("Base", n)
    def who(self):
        return "Base"
class Mixin:
    def who(self):
        return "Mixin"
class Sub(Mixin, Base):
    pass
class SubSub(Sub):
    pass
class Other:
    def __init__(self, a, b, c):
        print("Other", a, b, c)
class Both(Mixin, Base, Other):
    pass
for name, o in [("s", Sub(3)), ("ss", SubSub(4))]:
    print(name, type(o).__name__, o.who(), o.n, isinstance(o, Mixin))
b = Both(7)
print(type(b).__name__, b.who())
```

```
error: object layout: 'Both' is blind-cast to 'Sub' and read at e32, but member moved
to a shared position at e32 (_CG_int64 vs _CG_int64), in '__init__'
```

The two types it names are the same, so this may be a check that is too
strict; that has not been looked into. The compiler from before
[issues/232](../../issues/closed/232-inherited-init-ignores-the-mro.md) refuses
the same program when each class writes its own `__init__` calling
`Base.__init__`, so the fix there did not introduce it.

Two such classes alone, without the loop or a `who` in both `Base` and `Mixin`,
compile. Which of the two matters has not been tried.
