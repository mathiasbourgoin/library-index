# Intake Brief — durable-fs-minimal

**Date:** 2026-12-16
**Status: VALIDATED**
**Type:** api-change
**Trust boundary:** yes

## Goal

Extract the existing crash-safe `Fsio.atomic_write` implementation into a separately linkable, minimal OCaml library suitable for consumers such as the U026 certified baker, without pulling the SQLite index, MCP server, manifest scanner, or CLI dependencies. Extend that minimal POSIX library with the durable-state primitives needed to enforce a persist-before-sign lifecycle: typed reads, exclusive single-writer locking, and an explicit path/symlink/containment contract.

The API must preserve the existing publication boundary: success attests both file and parent-directory durability; a post-rename directory-sync failure remains distinguishable as `Published_but_not_durable`. It must fail closed on unreadable or malformed durable state and expose enough typed outcomes for a caller to distinguish genuine absence from corruption or I/O failure.

## Scope Boundary

What is explicitly OUT of scope:

- Baker-specific serialization, signing policy, high-watermark semantics, cryptography, and Tezos integration.
- Windows durability guarantees; the initial contract is explicitly POSIX/Unix.
- Network/HSM/remote-signer protocols.
- Silent symlink following or implicit containment policy; callers must opt into and verify a documented safe-root policy.
- Adding the complete `library_index` package as a baker dependency.

## Relevant Files

| File | Role | Key snippet |
|---|---|---|
| `lib/fsio.ml` | Existing durable replacement implementation | `write_all -> fsync file -> rename -> fsync directory`; typed `Published_but_not_durable` |
| `lib/fsio.mli` | Existing public durability contract | Successful return attests file and directory entry durability; callers currently resolve symlinks |
| `test/test_fsio.ml` | Existing fault-boundary tests | Covers ordering, pre/post-rename failure, cleanup, distinct temporary files, permissions |
| `dune-project` | Current monolithic package dependency surface | Package depends on SQLite, MCP, manifest and indexing libraries |
| `lib/dune` | Library module/dependency ownership | Must split the minimal durable module without changing existing consumers |
| `test/dune` | Test registration | Must register standalone durable-fs tests and concurrency/process fixtures |

## Architecture Notes

- Create a separately linkable minimal library/package (working name `durable_fs`) whose runtime dependency is only Unix/stdlib.
- Keep `library_index` source compatibility by depending on or re-exporting the minimal implementation rather than retaining a divergent copy.
- Typed read result must distinguish `Missing` (only genuine `ENOENT` at the intended target) from readable bytes, unreadable I/O, unsafe path/symlink, and decoder-reported corruption. A generic decoder hook may classify bytes without making this library own baker formats.
- Exclusive writer authority must be process-safe and held by an opaque handle for the complete caller lifecycle, not only one write. Lock contention and stale-process release semantics must be tested with separate processes.
- The safe-path contract must define whether the root and target may be symlinks, how containment is checked, and which races remain outside the pathname-based POSIX API. Prefer descriptor-relative/openat-style checks if supported cleanly; otherwise fail closed and state the residual race explicitly.
- `atomic_write` retains unique `O_EXCL` temporary creation, permission-before-file-sync, rename publication, directory fsync, cleanup, and typed post-publication uncertainty.
- Trust boundary heuristic matched `signature`, `integrity`, and locking/authority language; proposed value is `yes`.

## Quality Gates

```bash
# Build
dune build

# Tests
dune runtest

# Formatting
dune build @fmt
```

Additional acceptance tests must cover: two-process lock contention and release after exit; duplicate concurrent writers; genuine ENOENT versus permission/I/O error; corrupt decoder outcome; symlink/containment refusal; all atomic-write crash boundaries including `Published_but_not_durable`; and compatibility of existing `library_index` callers.

## Open Questions

_(empty; the POSIX-only, minimal-package, fail-closed contract is fixed by the consumer requirement)_
