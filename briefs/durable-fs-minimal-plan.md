# Plan — durable-fs-minimal

**Date:** 2026-12-16
**Status: VALIDATED**

## Sequential steps

1. **Establish the standalone package and compatibility façade** — Add a `durable_fs` package/library containing the existing atomic-write implementation; make `library_index` consume/re-export it; add a tiny consumer target and dependency-closure gate. Completion: existing atomic tests and external consumer build against the single implementation with only Unix/stdlib runtime dependencies.
2. **Add safe-root and typed read vertical slice** — Introduce safe-root/target abstractions, fail-closed containment and symlink validation, typed byte reads, and caller-decoder corruption classification; add the complete missing/corrupt/I/O/unsafe matrix. Completion: CHECK-2 passes and only intended-target ENOENT maps to `Missing`.
3. **Add exclusive lifecycle authority vertical slice** — Add opaque kernel-backed process locks bound to a protected target, protected read/write APIs, subprocess contention/termination/mismatch tests. Completion: CHECK-3 passes and no stale pathname is treated as ownership.
4. **Harden atomic publication under the new authority** — Route protected writes through the existing atomic implementation, preserve pre/post-rename semantics, expand concurrent/fault-boundary tests, and ensure the public contract states POSIX/residual race limits. Completion: CHECK-1 passes and `Published_but_not_durable` is preserved.
5. **Integrate and close the consumer graph** — Run full build/tests/format, standalone closure checks, documentation/opam generation, and adversarial regression tests. Completion: CHECK-4/CHECK-5 pass with one implementation and clean generated package metadata.

## Dependencies

Step 1 precedes all others because every new API must land in the separately linkable library rather than the index package. Step 2 precedes Step 3 because lock authority is bound to the validated target abstraction. Step 3 precedes Step 4 because safety-critical replacement must require the same live authority used by the read-modify-write lifecycle. Step 5 integrates only after all three authentic vertical slices pass independently.

## Identified risks

| Risk | Probability | Impact | Mitigation |
|---|---:|---:|---|
| OCaml Unix lacks a complete portable `openat`/`O_NOFOLLOW` surface | High | High | Expose a conservative POSIX contract, reject symlinks component-wise, document residual substitution race, never claim descriptor-relative guarantees not implemented. |
| Advisory locks behave differently across fork/descriptor duplication | Medium | High | Use separate-process tests for contention, explicit release, process exit, and same-process duplicate acquisition; document non-reentrancy. |
| Package split accidentally retains monolithic dependencies | Medium | High | Standalone consumer and Dune/opam dependency-closure check before integration. |
| Typed outcomes accidentally collapse an I/O failure to absence | Medium | Critical | Centralize target open/read mapping and exhaustively test ENOENT source, parent absence, permissions, decoder failure, and unsafe path. |
| Existing `library_index` callers depend on module wrapping details | Medium | Medium | Preserve the `Library_index.Fsio` façade while moving the implementation; run complete repository tests. |
| Lock + path validation has TOCTOU residuals | High | High | Bind lock and target identity in opaque handles, validate again at protected operations, state POSIX residual explicitly; no stronger certification claim. |

## Decisions made

| Point | Decision | Reason |
|---|---|---|
| Implementation ownership | One `durable_fs` implementation, `Library_index.Fsio` compatibility façade | Prevent divergent safety logic. |
| Lock primitive | Kernel advisory record/file lock held by opaque descriptor | Process death releases authority; pathname existence is not ownership. |
| Decoder boundary | Generic decoder hook returns typed corruption | Keeps baker schema out of infrastructure while preventing corruption-as-absence. |
| Symlink policy | Fail closed; do not silently resolve | Resolution can escape containment or change authority. |
| Platform | POSIX/Unix only in this version | Directory fsync and lock semantics are platform-specific. |
| Rollout | Add package and façade first; no dual implementation period | Avoid migration window with two sources of truth. |

## Assumptions

- The consumer can hold one opaque lock for its whole signing lifecycle rather than acquire per write.
- Advisory locking is acceptable for cooperating baker processes; hostile processes with filesystem write access are outside this primitive's authority.
- A safe root is created/owned with trusted permissions before this library opens a target.
- The package name `durable_fs` is available in this repository/opam namespace.

