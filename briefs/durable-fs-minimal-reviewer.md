# Reviewer Brief — durable-fs-minimal

**Status: VALIDATED**

## Audit first

- `durable_fs/` API and implementation ownership.
- `lib/fsio.ml/.mli` façade: no duplicated safety logic.
- Typed ENOENT/corruption/I/O mapping and safe-root validation.
- Lock authority binding/lifetime and real subprocess tests.
- Dune/opam closure and standalone consumer.

## Required behaviors

- Exact write/fsync/rename/directory-fsync ordering and typed post-publication uncertainty.
- Only intended-target absence under a valid safe parent maps to `Missing`.
- Unsafe/symlink/escaping paths and mismatched authority fail closed.
- Same-key processes exclude; different keys coexist; termination releases kernel authority.
- Existing index callers and complete tests remain green.

## High-risk review questions

- Can a missing parent, symlink race, permission error, or decoder exception initialize empty state?
- Can an arbitrary/mismatched lock handle authorize another target?
- Is any test-only injection reachable from the installed library?
- Does the minimal package really avoid the monolithic dependency graph?
- Are residual POSIX races described at the same strength as the implementation?

