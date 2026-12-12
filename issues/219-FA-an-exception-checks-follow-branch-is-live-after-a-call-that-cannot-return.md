# 219 — an exception check's follow branch is live after a call that cannot return

**Status: open, deferred 2026-12-11.** Found compiling shedskin
([issues/196](../../issues/196-compiling-shedskin-with-pyc.md)), where it
typed `python.parse_file` as `{None, Module}`. The frontend now stops the
one leak that mattered there; the FA fix below was built, passed the suite,
and was withdrawn on the measurement recorded here.

## Repro

```python
import sys

def parse(src):
    try:
        return Module(src)
    except SyntaxError:
        print("*ERROR*")
        sys.exit(1)          # never returns
```

Before the frontend change, `IFA_DBG_FUNES=parse` showed `parse`'s return
as `{None, Module}`. CPython can never return None here.

## Mechanism

Every call that can raise is followed by an exception check
(`emit_exc_check`, `python_ifa_build_if1.cc`): `t = exc_slot;
c = isinstance(t, None); if c`, with the follow (no exception) branch
first and the pending branch second. FA walks a function body once its
entry is reached. At the check after `sys.exit(1)` the call's edge does
not exist yet, so nothing says the follow branch is dead, and the walk
takes it. Here it falls off the end, and the implicit `None` joins
`fn->ret`. Nothing ever takes that back: a later pass learns that `exit`
only raises, but the follow branch has already been walked in that pass
as well, since the check is reached before the edge in every pass.

The general form: **the follow branch of the check after a call is live
whenever the walk reaches it, even when every callee of the call only
raises.** Any value flowing out of that branch is imprecise:
a fall-off `None`, an assignment after the call, the fall-through after a
failing `assert` (`__pyc_assert_fail__`).

## What was tried: cut the follow branch at quiescence

Patch kept outside the tree. The design, in `fa.cc`:

- **Hold.** When the walk reaches the check after a call
  (`call_exc_check_if`) and the call has no edges yet, hold the check's
  follow branch for that EntrySet (`exc_checks_held`) instead of walking
  it.
- **Release.** `release_callers` and `analyze_edge` resume a held
  branch as soon as a callee is seen that can return
  (`call_never_returns` false). `release_held_exc_checks` joined the drain
  loop's condition so a held branch is never stranded.
- **Decide at quiescence** (`decide_exc_follow_cuts`). Deciding when the
  walk first reached the check broke enum_basic (segfault),
  enum_init_methods and three more tests: on pass 0 a callee looks like it
  only raises before its returning path is walked. At quiescence, a
  structural least fixed point over the CFG computes "never returns": every
  path from entry to exit passes an `exc_exit` goto, or the pending branch
  of a check whose callees all qualify. A held check whose callees all
  qualify is cut, `(PNode, EntrySet)` in `exc_follow_cut`; any other
  held check is forced live and walked.
- **Code_IF** treats a cut follow branch as dead. Cuts are cleared at
  `simple_inlining`, fed to `probe_invalidation_closure` as a seed, and
  re-decided every pass, since every pass resets.
- Debug: `PYC_DBG_EXCCUT`, `PYC_EXCCUT=0`, `PYC_DBG_VIOLHIST`.

`make test` was green on both backends (677/0), and the repro and the
shedskin-shaped tests typed precisely.

## Why it was withdrawn

On the shedskin probe (issues/196 phase 1) the analysis never finished.

| | violations at the pass-49 settle | outcome |
| --- | --- | --- |
| baseline (`PYC_EXCCUT=0 IFA_PASS_LIMIT=48`) | 68 | settles |
| with the cut | 16049–16241 | runaway reanalyze promotions; 30–40 min caps, one 1h42m run |

The first reading, since found wrong: the cut removes the leak past a
failing `assert` (`ast_utils.py:162`, `assert isinstance(node, ast.AST)`
in `visit`), which had been masking `visit` contours whose `node` is not
an AST node. The frontend fix below touches no assert and produces **the
same runaway** (2026-12-12):

| | settle | the stage that acted on it | next reanalyze |
| --- | --- | --- | --- |
| the cut | 68 at pass 49 | TYPE_CONFL, 3132 confluences, +241 EntrySets (pass 48) | 16241, then 19180 |
| frontend fix | 63 at pass 51 | TYPE_CONFL, 3165 → 3190 confluences, +245 EntrySets | 17772, then no pass end in 8 min |

So the common factor is removing the fall-off `None` from
`parse_file`'s result (both changes do), not the assert. With the None
gone, TYPE_CONFL finds about 25 more confluences at a clean settle and
splits about 245 EntrySets at once, and the reanalyze after that split is
what explodes. Explained in issues/196 (2026-12-12): it is not a
defect. With the None gone, the analysis reaches the demand of shedskin's
visitor dispatch (`getattr(self, "visit_" + ...)`); CONST_DEMAND splits
`str.__add__` by constant so the name folds, the dispatch resolves, and
680 functions (shedskin's inference engine and C++ backend) are analyzed
for the first time. The violations are that code's first pass. Changing when cuts
were decided did not help (selective invalidation is irrelevant,
`ifa_selective` being 0; clearing at inlining; a lfp over the walk; a
structural lfp), which fits: the cut's timing was never the trigger.

The cut is right about CPython. It was withdrawn for the narrower frontend
fix because its value was measured only on small repros: the suite did
not need it, and the corpus was never swept with it.

## What landed instead (frontend, 2026-12-11)

The leak that mattered was the fall-off `None`.
`compute_no_return` (`python_ifa_build_syms.cc`) finds the functions that
never return normally, a syntactic least fixed point over Syms. A body
cannot complete when:

- it ends in `raise` or `return`;
- it is an `if` whose branches all cannot complete, with an `else`;
- it is a `try` whose body (with `else`) and every handler cannot
  complete, or whose `finally` cannot;
- it ends in a call that resolves, as build_if1 resolves it, to such a
  function: a plain name through `def_internal_fn`, or a module member
  (`sys.exit`) through `pyc_module_member`. Never by name.

A function with an explicit `return <value>` whose body cannot complete
gets no implicit fall-off `None` in `gen_fun_pyda`.
`tests/except_exit_no_none.py` failed to compile without it ("expression
has no type" in `visit`).

The other leaks remain: an assignment after a call that only raises, and
the fall-through after a failing assert.

## The cut on top of the frontend fix: measured, 2026-12-12

The patch reapplied over the frontend fix, to measure what the cut adds
beyond it. `make test` is green on both backends (678/0). Check sweeps
`check__default__082a486d+b3a4b1ea` and `check__PYC_LLVM_1__082a486d+b3a4b1ea`
against the frontend fix alone (`…+40e26111`):

- no verdict changed on either backend, and warnings are unchanged (62 C,
  61 LLVM). The four timeouts of the earlier pair, taken under load, all
  pass here.
- contours moved in 22 of 77 programs, in both directions, the same on
  both backends. In total, EntrySets went from 37201 to 37197 and
  CreationSets from 157397 to 157365. The largest moves:
  tonyjpegdecoder −10 ES / −25 CS, pylife −23 CS, plcfrs −7 ES,
  minilight +16 ES / +10 CS.

So, past the frontend fix, the cut buys nothing a program shows: about
0.02% of contours, net, and not monotone. It was not committed. The design
above is the record; the patch was not kept in the tree.

## To reopen

The cut on its own merits: it was measured on the corpus (above) and buys
nothing there past the frontend fix. Reopen it when a program needs one of
the leaks it closes and the frontend fix does not: an assignment after a
call that only raises, the fall-through after a failing assert, or a
method that only raises.
