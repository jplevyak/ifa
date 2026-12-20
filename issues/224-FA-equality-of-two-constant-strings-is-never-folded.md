# 224 — FA: equality of two constant strings is never folded

**Status:** open, filed 2026-12-17 from
[pyc issues/196](../../issues/196-compiling-shedskin-with-pyc.md). One
instance has a frontend workaround (below), which this issue's fix is to
replace.

## Symptom

```python
# modx.py, imported by the program
def only_main():
    print("modx main ran")

if __name__ == "__main__":
    only_main()
```

Each module's `__name__` is a global assigned one constant string
(`python_ifa_main.cc`, `build_module_attributes_if1`), so the test compares
two constants: `"modx" == "__main__"`. The analysis does not fold it, so
`only_main` is reached, analysed and compiled though CPython never runs it.
The output is right; the program is not.

On shedskin this decided the shape of the whole analysis. `phase1.py`
imports `shedskin.driver`, whose last lines are
`if __name__ == "__main__": main()`. Unfolded, `main()` -> `translate()`
-> `infer.analyze()` + `cpp.generate_code()` are reached, and once the
visitor's computed name folds (pass 56) about 1,500 functions of the code
generator flood the start-merged list CreationSet: 22 -> 17,002 violations,
then out of memory at 20.7 GB (issues/196, 2026-12-17 entry). It also
made the program's one `GlobalInfo` two CreationSets: `translate()`'s
restart path is a second caller of `configure()`.

## Mechanism

- `str.__eq__` (`__pyc__/01_str.py`) is
  `__pyc_c_call__(bool, "_CG_str_eq", ...)`: a C call, whose result is
  `bool` whatever its operands. Nothing folds it, even when both operands
  are single constants.
- It is also one library EntrySet for every `==` on strings in the
  program, so even a foldable equality would see the union of every
  caller's constants. This is the shared-callee shape of
  [223](223-FA-a-constant-demand-on-a-shared-callee-splits-every-caller.md).
  `str + str` folds only because `P_prim_strcat` folds two constants and
  CONST_DEMAND can split `str.__add__` per site when a demand asks for it.

## The fix this needs

1. A str-equality primitive whose transfer function gives `True`/`False`
   when both operands are single constants (and `bool` otherwise), used by
   `str.__eq__`/`__ne__` in place of the C call.
2. A demand that splits the shared contour per constant for the site that
   needs it. The open question: **what is the demand?** The branch the
   comparison controls makes code reachable that CPython never runs, but
   no violation points at it, and "an unfolded condition" is a fact, not a
   demand. Candidates to weigh: a violation downstream of the branch whose
   CONST_DEMAND walk reaches the condition (`controlling_ifs`), which on
   shedskin would arrive only after the surge it should prevent; or a
   control demand that treats a condition over constants-only operands as
   decidable. Settle this before implementing; see AGENTS.md on facts
   versus demands.

## The frontend workaround (2026-12-17, to be removed by this fix)

`python_ifa_build_if1.cc`, `fold_module_name_compare`: a `==`/`!=` between a
module's `__name__` (a `PY_name` resolving to `PycModule::name_sym`) and a
str literal folds at lowering to `True`/`False`, unless some code stores to
that `__name__` (`stored_module_names`, recorded in `build_syms`). Exact
CPython semantics, so it is not flagged. `tests/module_name_main_guard.py`
covers both orders, `!=`, and a module that stores `__name__`. When this
issue's fix lands, delete the fold and confirm the test still passes and
the guarded body is still absent from the generated C.

**Second part: the branch is pruned too (`folded_if_condition`).** Folding
the comparison was not enough. On shedskin, `driver.main()` inside the
folded guard stayed reachable from pass 2 (`PYC_DBG_ESEDGES=main@driver.py,2`
showed its one in-edge, from `__pyc_init_shedskin_driver__` at
`driver.py:268`). So when a folded comparison is an `if`/`elif` test,
`build_if_pyda` emits only the live branch. That the analysis does not
prune a branch whose test is a constant `False` is a second defect of the
same shape as this one, and it is part of this issue: the fix must make
`if <constant-false>:` leave its body unreached, and then both parts of
the workaround are deleted.

## Verification

- `modx.py` above: `only_main` absent from the generated C without the
  frontend fold.
- `tests/module_name_main_guard.py` on both backends, with the fold
  deleted.
- `make test`; a corpus `check` sweep with no verdict change.
