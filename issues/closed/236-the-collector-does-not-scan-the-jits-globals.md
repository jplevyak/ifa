# 236 — the collector does not scan the JIT's globals

**Status:** closed 2026-12-26; found the same day, reported by the langwb session, which fixed it there
(langwb `3c745268`). Reproduced in pyc the same day.

## Symptom

Under `-j` an object held only by a module global is collected, and its memory reused: a silent
wrong answer or a false exception. A program that fills a list and a dict at module level, then
allocates in a loop, prints under `GC_INITIAL_HEAP_SIZE=1048576 pyc -j`:

    Unhandled exception: list index out of range

The built program is right, and so is `-j` with the default heap: pyc reserves a large heap at
start (ifa/common/common.h), so no collection runs until a program has allocated past it. That
hides the bug, it does not remove it. One REPL session tried the same way was right.

## Cause

Boehm finds a linked program's data segments itself. The memory LLJIT puts a module's globals in
is unknown to it, and `ifa/codegen/jit.cc` registers nothing.

## Fix

langwb's (`3c745268`), unchanged: `GCRootsPlugin` (jit.cc), an ObjectLinkingLayer plugin, calls
GC_add_roots on each writable section after fixup and GC_remove_roots before the JIT unmaps it.
Both places that make an LLJIT add it. One that cannot is an error, not a JIT without roots.

## Verification

`test_explorer.py` runs the program above under `-j` with a 1 MB first heap; it failed before.
It and a REPL session are right with LLVM 20 and 23 on x86-64 Linux. macOS and arm64 were not
tried: the release workflow's runs are their first.
