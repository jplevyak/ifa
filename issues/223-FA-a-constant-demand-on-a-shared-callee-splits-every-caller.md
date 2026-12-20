# 223 — FA: a constant demand on a shared callee splits every caller

**Opened 2026-12-16** while getting shedskin to compile under pyc
([issues/196](../../issues/196-compiling-shedskin-with-pyc.md)), with
[221](221-FA-an-immediately-called-bound-method-mints-a-closure-creation-set.md)'s
`PYC_BOUNDSITE=1` on. **Status: open.** The fix is implemented behind
`PYC_CONSTSITE=1` (off by default); the shedskin result is still being
measured.

## Symptom

Shedskin's visitor does:

```python
method = "visit_" + node.__class__.__name__
visitor = getattr(self, method, None)
```

pyc refuses it at `ast_utils.py:166`: "the attribute name is not known at
compile time". With the stall limit raised so the late stages run
(`IFA_NONIMPROVE_LIMIT=200`), the analysis then blows up:

- pass 87: CONST_DEMAND nominates 25 formals;
- pass 88: TYPE_CONFL mints 246 EntrySets, all of them builtin operators
  (`str.__add__` 97, `__ge__` 35, `__eq__` 32, `__lt__` 24, …);
- pass 89: runs for over an hour.

The default run never got that far: the stall guard stopped all splitting
at pass 74, before VIOLATION or CONST_DEMAND had a turn (TYPE_CONFL or
CS_DEF_PARTITION acted on every pass 0–74).

## Where the constant is lost

`IFA_DBG_NAMEBT=2`, with types added to its trace, in the failing `visit`
contour (es3133):

| step | type |
| --- | --- |
| `node` (formal) | `Module`, one class |
| `node.__class__` (`typeof`) | `Module` |
| `.__name__` (`class_name`) | a constant |
| `"visit_" + name`, a call into `str.__add__` es5707 | `str` |
| `method` | `str`, refused by `to_symbol` |

`visit` is already split by class, which is
[issues/225](../../issues/closed/225-a-visitor-over-a-heterogeneous-tree.md)'s
mechanism working. The name is a constant. The constant is lost in
`str.__add__`, whose one contour the whole program shares: some callers
pass non-constant strings, so its formals are plain `str` and its result
can't fold. The issues/225 walk then finds no multi-class formal and,
correctly, does nothing.

## Why the fix fanned out

CONST_DEMAND (ifa/151) does reach the right confluence: its walk goes down
into es5707 and nominates its `self` and `x` (52 and 51 constants). But a
nomination keeps constants apart on EVERY edge into the contour, so all 52
callers' literal pairs got their own contours (97). Only the visitor's
call site asked for it.

The same demand also nominated int `__add__`, `__iadd__`, `__sub__`,
`__mul__`, `__lt__`, `__and__` and `__rshift__`. It got there by seeding
the branch conditions that control the violating statement, and those of
every call site it climbed through. The name's value doesn't depend on any
branch: these nominations are unrelated to the demand.

The other 11 nominations come from three NOTYPE violations, which are
"make this arm dead" demands, ifa/151's intended case:

- `logging.py:123`'s `args[0]` on an empty tuple;
- a `tuple.__getitem__`;
- a `dict.__contains__`.

## The fix (PYC_CONSTSITE=1)

For a VALUE demand: a `to_symbol` argument violation, or the NOTYPE
violation on that `to_symbol`'s result, which is the same demand one step
later.

1. **Only the demanded call site.** When the walk reaches a callee's formal
   through a call result (entered downward from caller Y), the nomination
   records the call sites of Y's edges into it (`const_sites`, a durable
   decision keyed by contour, riding `split_origin` like `const_positions`).
   Edges from those sites are separated from the rest and partitioned by
   constant; the other callers stay merged, by type. The demand decides
   WHETHER; the call site only names WHICH edges. That is the AGENTS.md
   refinement's test.
2. **No control seeds.** Neither the violating statement's controlling
   branches nor those of the call sites the walk climbs through.

A control demand (NOTYPE elsewhere, or a primitive argument other than
`to_symbol`) is unchanged. Restricting it to the demanded site broke
`tests/itertools_more.py` (`nexti >= stop` in `islice`): there the
separation the demand needs comes through the shared contour's other
callers too. Whether control demands on heavily shared operators need
their own bound is a separate question. Shedskin's three NOTYPE demands
are where to measure it.

## Measurements

Repro (scratch, not yet a test): the visitor above, plus 20 unrelated
`"pN_" + ...` concatenations, half constant and half not, so `str.__add__`
is shared.

| | `str.__add__` contours | output |
| --- | --- | --- |
| off | 25 | CPython's |
| `PYC_CONSTSITE=1` | 3 (one per visited class, one for the rest) | CPython's |

Suite (C backend, `PYC_CONSTSITE=1`): 672 passed, 8 failed. The 8 are the
known CPython-3.13 failures, the same as with the flag off.

Shedskin (`PYC_BOUNDSITE=1 PYC_CONSTSITE=1 IFA_NONIMPROVE_LIMIT=200`),
pass 87 nominations and pass 88 mints:

| | off | `PYC_CONSTSITE=1` |
| --- | --- | --- |
| `str.__add__` (es5707) nomination | all edges | 1 site (from `visit`, es1707) |
| `str.__add__` contours minted at pass 88 | 97 | **1** |
| int operator contours minted at pass 88 | 149 | 132 |
| total minted at pass 88 | 246 | 133 |
| pass 89 | over an hour | still over 40 minutes (stopped) |

The value demand is fixed; the first stop condition holds. Every int
operator nomination now comes from the three NOTYPE control demands. The
ones previously attributed to the `getattr` violation (`__add__`,
`__iadd__`, `__sub__`, `__and__`, `__rshift__`) now come from av707906 (the
`dict.__contains__` one). Whether `ast_utils.py:166` compiles is not yet
known, because the run never finished pass 89.

**Stop conditions (written before the shedskin run):**

- if pass 88 still mints dozens of `str.__add__` contours, the model is
  wrong;
- if `ast_utils.py:166` still refuses the name, the model is wrong.

## Also found

- The cascade gate starves VIOLATION and CONST_DEMAND on shedskin for 74
  passes, and the stall guard then ends the run. A demand that only those
  stages answer is never asked at the default limits. This is the
  [ifa/157](closed/157-FA-all-demand-must-be-evaluated-at-quiescence.md)
  question: the types are converged when each stage runs, but on this
  program the lower stages never run.
- `str.__add__` is a pyc library method over `P_prim_strcat`, so every
  `a + b` on strings shares its contours. A string `+` lowered to the
  primitive directly would fold in place and never reach a shared contour.
  Not pursued; noted as the alternative.
