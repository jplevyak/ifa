# 234 — the analysis could stop right after moving a call to a contour it had not analysed

**Status:** closed 2026-12-26. Found and fixed in langwb (`ab8e0321`); ported from there.

## Symptom

`clone()` sent a call to another contour's body: a silent wrong answer, or a crash. langwb met
both. No pyc program is known to: 45 tests compiled at each pass limit from 2 to 10 gave the
right answer or a refusal every time.

## Cause

A split rebinds a call edge to an EntrySet that has not been analysed for it. One more pass,
which may not split, has to run before the result is used (`settle_pass_pending`). Two ways out
of the loop skipped it:

1. a split on the last allowed pass (`analysis_pass == pass_limit`): the loop condition ended the
   loop, not `extend_analysis`, which is what asks for the settling pass;
2. a pass whose only work was a stable ledger route: it moves edges but is not called progress
   ([055](055-FA-set-dunder-method-triggers-fa-nonconvergence-on-plcfrs.md)), so the analysis counted as converged.

## Fix

Both now ask for the settling pass: the first in `analyze_to_convergence`, the second through
`stable_route_moved`.

## Verification

`ifa/tests/ir/fa-converge/06_pass_cap_settles.ir` runs at pass limit 1. At 0 the analysis now
stops one split earlier, with violations left. Its expected output is unchanged.
