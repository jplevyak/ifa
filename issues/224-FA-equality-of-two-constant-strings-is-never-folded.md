# 224 — FA: equality of two constant strings is never folded

**Status:** open, filed 2026-12-17 from
[pyc issues/196](../../issues/196-compiling-shedskin-with-pyc.md). One
instance has a frontend workaround (below), which this issue's fix is to
replace. Its second part, a branch on a constant `False`, was fixed
2026-12-22.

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

**Second part, fixed 2026-12-22: a branch on a constant `False`.** With the
comparison folded, `driver.main()` was still reachable from pass 2, so
`folded_if_condition` made `build_if_pyda` emit only the live branch. The
claim here was that the analysis does not prune such a branch. It does. It
was not given the constant:

- The frontend passed a folded comparison through `__pyc_to_bool__`, since
  a `==` is not a bool by its form. `bool.__pyc_to_bool__` starts as one
  contour for the program, so the constant `False` came back as `bool`
  until that contour split per constant, and the body was analysed for the
  passes in between. Two small programs, by pass (reachable = has an
  EntrySet): with one test in the program, never reached; with several
  run-time tests beside it, reached in passes 0 and 1, gone in pass 2.
- A value that is already a bool needs no `__pyc_to_bool__`. `holds_bool`
  (`python_ifa_build_if1.cc`) says so by the expression's form or by
  `ctx.bool_vals`, which a folded comparison now joins, and every test site
  asks it: `if`, `elif`, `while`, `assert`, a comprehension's `if`, a match
  guard, `and`/`or`, a conditional expression. The body is then unreached
  from the first pass, and `folded_if_condition` is deleted.
- `isinstance` tests were already in `bool_vals` but only `and`/`or` asked,
  so they lose the call too. Corpus: every verdict and warning unchanged,
  EntrySets 37034 -> 36899, CreationSets 158671 -> 156584, containers equal.
  Four `CALLS: direct=` goldens fell by exactly the removed calls
  (`PYC_DBG_CALLS=2` names them).

Not yet confirmed on shedskin itself, where the second part was found.

The change also moved ids, which exposed an unrelated defect in the
numeric-coercion warning (`tests/numeric_rows_split_by_caller.py`): the
count of widened lines was wrong under 4 of 12 id paddings, before the
change as well as after. `extract_contour_user_loc` named a contour's line
from the first entry of `es->edges`, a hash set that keeps callers a split
has moved elsewhere. It now takes live callers only, in id order: 12 of 12.

Seen once, not explained: with the comparison fold disabled by hand, the
`modx.py` program above fails its C compile (`t2 = _CG_writeln();`, a
`void` assigned to a value). Three ordinary programs of that shape compile.
Check it when the comparison fold is removed.

## Verification

- `modx.py` above: `only_main` absent from the generated C without the
  frontend fold.
- `tests/module_name_main_guard.py` on both backends, with the fold
  deleted.
- `make test`; a corpus `check` sweep with no verdict change.
