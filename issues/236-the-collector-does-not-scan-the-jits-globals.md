# 236 — the collector does not scan the JIT's globals

**Status:** open. Found 2026-12-26; reported by the langwb session, which fixed it there
(langwb `3c745268`). Reproduced in pyc the same day.

## Symptom

Under `-j` an object held only by a module global is collected, and its memory reused: a silent
wrong answer or a false exception. A program that fills a list and a dict at module level, then
allocates in a loop, prints under `GC_INITIAL_HEAP_SIZE=1048576 pyc -j`:

    Unhandled exception: list index out of range

The built program is right, and so is `-j` with the default heap: pyc reserves a large heap at
start (ifa/common/common.h), so no collection runs until a program has allocated past it. That
hides the bug, it does not remove it. One REPL session tried the same way was right; whether the
REPL is safe is not known.

## Cause

Boehm finds a linked program's data segments itself. The memory LLJIT puts a module's globals in
is unknown to it, and `ifa/codegen/jit.cc` registers nothing.

## Proposed fix

langwb's: an ObjectLinkingLayer plugin that calls GC_add_roots on each writable section after
fixup and GC_remove_roots before the JIT unmaps it, added where each LLJIT is made
(`llvm_jit_execute_impl`, `make_persistent_jit`). Check it on LLVM 20 as well as 23, and on macOS,
where the release builds run.

## Verification

The program above under `-j` with a 1 MB initial heap matches CPython, and the REPL likewise.
