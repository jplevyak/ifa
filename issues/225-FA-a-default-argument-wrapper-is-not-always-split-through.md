# 225 — FA: a call that omits a default argument is not always split like one that passes it

**Status:** open, filed 2026-12-22 from
[pyc issues/207](../../issues/207-core-library-batch.md). `enumerate`, where
it was met, has a frontend workaround (below).

## Symptom

`enumerate(x)` had one parameter. Given CPython's second one,
`def enumerate(iterable, start=0)`, `shedskin_examples/plcfrs` stopped
compiling: "cannot resolve the call to '__eq__' (candidates:
ChartItem.__eq__, ChartItem.__eq__)", after three to seven warnings that
`__getitem__` "reaches two versions of it for one receiver object".

It depends on id order. Under paddings of the prelude with N inert classes:

| `enumerate` | N = 0..5 |
| --- | --- |
| one parameter (before) | compiles at all 6 (and at 6, 7) |
| `start=0`, used | fails at 0, 1, 2, 3 |
| `start=0`, not used by the body | fails at 0, 1, 2, 3 |
| one parameter, the class still taking a start value | compiles at all 6 |

So the second parameter is not the cause and neither is the counter's
type. The difference is that a call omitting an argument matches a
`default_wrapper` (`python_ifa_sym.cc`), whose body calls the function: one
contour layer more between the call site and the creation point of
`__enumerate_iter__`.

## The workaround

`build_builtin_call_pyda` passes the default itself for a one-argument call
of the library's `enumerate`, so no wrapper is made; plcfrs then compiles at
N = 0..11. Every other function with defaults still has the wrapper.

## Next step

Delete that block and compare, at N = 0 and N = 4, which EntrySets of the
wrapper and of `enumerate` exist at the end (`IFA_DBG_FUNES=enumerate`).
Two candidate fixes: split through a wrapper as if it were its callee; or
make no wrapper when every omitted default is a constant, filling the
constants at the call edge. The second would also remove a contour per
call shape program-wide. Stop condition: if the wrapper's contours are the
same at N = 0 and N = 4, the wrapper is not where the split is lost.

## Verification

plcfrs at N = 0..11 with the block deleted; `make test`; a corpus sweep with
no verdict change.
