# Implementer Brief — durable-fs-minimal

**Status: VALIDATED**

## Goal

Implement the validated spec in five vertical slices while preserving one atomic-write implementation and the existing `Library_index.Fsio` API.

## Scope boundary

Do not add baker serialization/policy, signer protocols, Windows claims, or the complete index dependency to consumers. Do not silently follow symlinks or claim descriptor-relative safety unless implemented.

## Files

- `dune-project`, generated opam templates/files — package declaration and minimal dependency surface.
- `lib/dune`, `lib/fsio.ml`, `lib/fsio.mli` — compatibility façade only after implementation moves.
- `durable_fs/` (new) — minimal library implementation and public interface.
- `test/dune`, `test/test_fsio.ml`, `test/test_durable_fs.ml` (new) — compatibility and full behavior matrices.
- `examples/durable_fs_consumer/` (new) — authentic standalone consumer/closure target.
- `specs/durable-fs-minimal.md`, task briefs/state/friction artifacts — pipeline evidence.

## Sequential steps

1. Add package/library and move atomic implementation without semantic change; preserve façade; prove standalone closure.
2. TDD typed safe reads/path validation and decoder corruption.
3. TDD opaque process lock and authority-bound protected operations with subprocess tests.
4. Integrate authority with atomic writes and expand publication/concurrency tests.
5. Run all spec checks, complete gates, generated metadata, and document residual POSIX race.

## Quality gates

```bash
dune exec test/test_durable_fs.exe -- test durable-fs atomic-write
dune exec test/test_durable_fs.exe -- test durable-fs typed-read-and-paths
dune exec test/test_durable_fs.exe -- test durable-fs process-lock
dune build @durable_fs_consumer
dune build
dune runtest
dune build @fmt
```

## Risks and assumptions

Prioritize ENOENT provenance, symlink/containment TOCTOU, lock behavior across processes/fork, module wrapping compatibility, and exact minimal closure. Treat an unexpressible no-follow guarantee as a documented residual, never as satisfied.

