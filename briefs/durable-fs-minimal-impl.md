# Implementation Brief — durable-fs-minimal

**Date:** 2026-12-16
**Mode:** full
**Status:** COMPLETED

## Modified files

| File | Type of change | Reason |
|---|---|---|
| `durable_fs/durable_fs.ml/.mli`, `durable_fs/dune` | addition | Minimal Unix-only durable-state implementation and public API |
| `lib/fsio.ml`, `lib/dune` | modification | Compatibility façade consumes the single implementation |
| `dune-project`, `durable_fs.opam.template`, generated `durable_fs.opam` | addition/modification | Separately installable package |
| `test/test_durable_fs.ml`, `test/dune` | addition/modification | Typed read/path and real subprocess lock coverage |
| `examples/durable_fs_consumer/` | addition | Authentic standalone consumer boundary |
| `specs/`, `briefs/`, `skills-meta/friction.jsonl` | pipeline artifacts | Contract, plan, manifest, evidence and friction |

## Decisions made

The implementation owns atomic replacement in `Durable_fs`; `Library_index.Fsio` is a compatibility façade. Safe targets are relative to an established real directory, reject dot/dot-dot and symlink components, and require an existing parent. Lock authority combines a process-local non-reentrancy registry with a kernel `lockf` descriptor; the pathname is rendezvous only. Protected writes expose post-rename uncertainty as `Published_uncertain`, while compatibility callers retain the original exception.

The POSIX pathname API cannot eliminate every hostile component-substitution race with the available OCaml Unix surface; the contract stays explicitly cooperative/POSIX and rejects observed symlinks without claiming `openat`-level hostile-filesystem containment.

## Quality Gates

- [x] Build: `dune build` ✅
- [x] Tests: `dune runtest` ✅ (complete existing suite plus 4 new focused cases)
- [x] Format: `dune build @fmt` ✅
- [x] Focused durable test: `dune exec test/test_durable_fs.exe` ✅
- [x] Compatibility test: `dune exec test/test_fsio.exe` ✅
- [x] Consumer: `dune build examples/durable_fs_consumer/main.exe` ✅

## Points of attention for review

Review ENOENT provenance, same-process registry cleanup, fork/exec lock semantics, symlink residuals, and package closure. Verify `Library_index.Fsio` contains no second implementation.

## Identified out-of-scope

Hostile writers that ignore the advisory lock, Windows, descriptor-relative C stubs, baker record formats, and signer policy remain outside this package.

## Ratchet

- **Finding:** lock-symlink-follow
  **Check:** `test/test_durable_fs.ml` (`lock symlink`)
  **Red command:** `dune exec test/test_durable_fs.exe -- test durable-fs process-lock 1`
  **check_encodable:** true
- **Finding:** protected-publication-check-vacuous
  **Check:** `test/test_durable_fs.ml` (`protected publication boundary`)
  **Red command:** `dune exec test/test_durable_fs.exe -- test durable-fs atomic-write`
  **check_encodable:** true
