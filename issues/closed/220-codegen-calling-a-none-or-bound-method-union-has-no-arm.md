# 220 — calling a {None, bound method} value whose target depends on the bound object's class has no codegen arm

**Status: closed 2026-12-25** by [issues/255](../../../issues/closed/255-a-bound-method-kept-in-a-variable-from-one-of-several-classes.md):
the object is loaded from the closure, and the call becomes a method send. Filed 2026-12-16. Found while reducing shedskin's visitor
(`ast_utils.py`'s `visit`, [issues/196](../../../issues/196-compiling-shedskin-with-pyc.md)).
Not on shedskin's critical path yet: its analysis fails first. Test:
`tests/getattr_default_bound_method_union.py` (a `.known_issue` until then).

## Repro

```python
class ConstVisitor:
    def visit_Module(self, node):
        print("const module")
class GenerateVisitor:
    def visit_Module(self, node):
        print("gen module")
for v in [ConstVisitor(), GenerateVisitor()]:
    m = getattr(v, "visit_Module", None)
    if m:
        m(1)
```

FA types it. Codegen refuses:

```
codegen: the dispatch of 'visit_Module' has no arm for receiver type(s) closure (_CG_ps…):
no tag compare, None test or direct candidate claims them (ifa/102)
```

`m = v.visit_Module if v else None` fails the same way. CPython prints
`const module` then `gen module`.

## What works, and why

Without the `None` default (`m = getattr(v, "visit_Module")`, or
`m = v.visit_Module`), the bound method never survives as a value: the call
resolves to a method send on `v`, and the C backend calls through the shared
method slot on the instance (`((T*)v)->e29)(v)`).

With `None` in the union, `m` is a phi of `{None, closure}` and stays a
value. The call's candidates are the two `visit_Module` functions, and the
dispatch operand is the closure. `poly_dispatch_coverage`
(`ifa/codegen/codegen_common.cc`) asks every member of the operand's type
for an arm: `None` is claimed by the nil test, but the closure member is
claimed by no class-tag compare, plain-function identity or direct
candidate, because the class that decides the target is the bound object's
(the closure's stored `self`), not the closure's own.

## What the arm has to do

After the nil test: load the closure's bound receiver, compare its class
tag (or call through its method slot, as the no-None case does), and call
that class's candidate with the receiver prepended. Both backends need it
(`cg.cc` and `cg_emit_llvm.cc` share `poly_dispatch_coverage`).

## Verification

`tests/getattr_default_bound_method_union.py` on both backends; the
`getattr(self, "visit_" + name, None)` visitor shape (`vis2`-style, two
visitor subclasses sharing a base `visit`) as a second case.
