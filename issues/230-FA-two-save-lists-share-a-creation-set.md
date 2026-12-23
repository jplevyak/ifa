# 230 — two classes' save lists share one CreationSet, and nothing separates them

**Open. A compile error, not a wrong answer. Found 2026-12-23 (pyc issues/207).**

```python
import io, os
from contextlib import redirect_stdout, chdir
buf = io.StringIO()
def tmp():
    return "/tmp"
with chdir(tmp()):
    print(os.path.realpath(os.getcwd()))
try:
    with redirect_stdout(buf):
        raise ValueError("x")
except ValueError as e:
    print("back", e)
```

`chdir` and `redirect_stdout` each keep what they replace in a list,
`self._old_cwd = []` and `self._old_targets = []`. The two lists end up as one
CreationSet with elements `{str, StringIO, file}`, and `os.chdir` refuses it.

At the last pass (`IFA_DBG_CSDEFSPLIT=1 IFA_DBG_ELEMCONF=1`):

```
[csdefsplit] cs=2696 sym=list KEY sets=1 defs=2 groups=1 informative=1
[esblock]    cs=2696 candidates=1: es136/__setitem__
ELEMCONF FUSED cs=2696 sym=list defs=2 classes=3: str StringIO __pyc_file__
```

The demand is there and the two creation points are named, but both are on the
same assign sets, so the partition has one group.

Either `with` alone compiles, as do both without the exception. A copy of the
two classes in the program itself, with one-line bodies, also compiles
(measured), so what makes the difference is not known yet.
