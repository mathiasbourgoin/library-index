---
name: roster-spec
type: spec
status: live
feature: minimal POSIX durable filesystem primitives
brief: briefs/durable-fs-minimal-intake.md
date: 2026-12-16
version: 1.0.0
---

# Spec — Minimal POSIX Durable Filesystem Primitives

## Clarifications

| Q | A |
|---|---|
| Is this a second implementation of `Fsio.atomic_write`? | No. The minimal library becomes the single implementation; `library_index` consumes or re-exports it. |
| What does a successful atomic write attest? | The bytes, permissions, rename, and parent directory entry have been flushed successfully. |
| How is post-rename uncertainty represented? | Only as typed `Published_but_not_durable`; it is never collapsed into an ordinary pre-publication failure. |
| What qualifies as missing durable state? | Only target lookup/open returning `ENOENT` after the safe-root/path checks. Other errors fail closed. |
| Does the library parse baker records? | No. It returns bytes and supports a caller decoder whose rejection is represented distinctly as corruption. |
| What is the lock lifetime? | An opaque process lock is held across the caller's complete read/authorize/write/sign/write lifecycle and released explicitly or at process exit. |
| Are symlinks accepted? | Not silently. Safe-root APIs reject symlinked or escaping components and document the residual POSIX race/descriptor contract. |
| Is Windows certified? | No. The first contract is explicitly Unix/POSIX. |

## User Stories

### US-1: Durable publication boundary (Priority: P0)
As a safety-critical OCaml consumer, I want one minimal atomic replacement API so that a successful return proves the new state and its directory entry survived the required sync boundary.

**Why this priority**: signing must never begin from state that was merely buffered or ambiguously published.

**Scope**: This story does NOT cover record decoding or lock ownership.

**Independent Test**: inject failures at write, file-sync, rename, and directory-sync and observe the typed boundary and target contents.

**Acceptance Scenarios**:

1. **Given** an existing `state` containing `old`, **When** `atomic_write state new` succeeds, **Then** the observed order is write, file fsync, rename, directory fsync and the target contains `new`.
2. **Given** an existing `state`, **When** write, file sync, or rename fails, **Then** the old target remains and no temporary file remains.
3. **Given** rename succeeded but directory sync fails, **When** the call returns, **Then** it raises `Published_but_not_durable` and the target may already contain `new`.

### US-2: Fail-closed durable reads and paths (Priority: P0)
As a high-watermark store, I want absence, unreadable state, corruption, and unsafe paths distinguished so that only genuine absence can initialize an empty store.

**Why this priority**: treating corruption or path substitution as absence can authorize a conflicting signature.

**Scope**: This story does NOT define the consumer's record schema.

**Independent Test**: exercise missing, readable, decoder-rejected, permission/I/O, symlink, and escaping paths through the public API.

**Acceptance Scenarios**:

1. **Given** a safe contained target that does not exist, **When** it is read, **Then** the result is typed `Missing`.
2. **Given** readable bytes rejected by the supplied decoder, **When** decoded read runs, **Then** the result is typed corruption and never `Missing`.
3. **Given** a symlinked/escaping component or non-ENOENT I/O failure, **When** read or write is attempted, **Then** the operation fails closed with a typed unsafe-path or I/O result.

### US-3: Exclusive lifecycle authority (Priority: P0)
As a signer lifecycle, I want an opaque process-safe exclusive lock so that two baker processes cannot concurrently authorize writes for the same key.

**Why this priority**: atomic replacement alone does not prevent two individually valid but conflicting read-modify-write cycles.

**Scope**: This story does NOT schedule requests or implement signer policy.

**Independent Test**: run separate processes contending for the same lock and a different lock, then kill/release the holder and retry.

**Acceptance Scenarios**:

1. **Given** process A holds key `K`, **When** process B requests `K`, **Then** B receives typed contention and cannot obtain a writable handle.
2. **Given** process A holds key `K1`, **When** process B requests `K2`, **Then** both authorities may coexist.
3. **Given** a holder exits or explicitly releases, **When** another process requests the same key, **Then** it can acquire the lock without treating a stale pathname as ownership.

### US-4: Minimal consumer surface (Priority: P1)
As an Octez consumer, I want a separately linkable Unix-only package so that durable state does not pull the indexer's SQLite, MCP, manifest, or CLI graph.

**Why this priority**: dependency minimization reduces the certified baker's TCB.

**Scope**: This story does NOT migrate every unrelated internal filesystem helper.

**Independent Test**: build and link a tiny external consumer using only the minimal package and inspect its declared dependency closure.

**Acceptance Scenarios**:

1. **Given** a clean opam/dune context with Unix and stdlib, **When** the minimal library is built, **Then** it requires no SQLite, MCP, TOML, regex, manifest, or index modules.
2. **Given** existing `library_index` callers, **When** the split lands, **Then** their build and tests remain green against the single implementation.
3. **Given** a tiny external program, **When** it links durable read, lock, and write, **Then** it runs without linking the `Library_index` module graph.

## Challenges

| ID | Story | Challenge | Resolution |
|---|---|---|---|
| C-1 | US-1 | Rename publishes before directory durability; a generic exception loses this distinction. | Preserve and test `Published_but_not_durable` as the sole post-publication uncertainty. |
| C-2 | US-1 | Temporary names may collide across concurrent writers. | Continue unique `O_EXCL` creation and test concurrent/distinct paths. |
| C-3 | US-2 | `ENOENT` can arise from a missing parent rather than the intended target. | Safe-root validation must establish the parent/root; only target absence maps to `Missing`. |
| C-4 | US-2 | Pathname validation followed by open is vulnerable to substitution races. | Prefer descriptor-relative/no-follow operations; if the OCaml Unix surface cannot express them, reject symlinks, document the residual race, and expose no stronger claim. |
| C-5 | US-2 | A generic decoder exception could be confused with filesystem failure. | Decoder rejection is captured as typed corruption, separately from typed I/O failure. |
| C-6 | US-3 | A lock-file's existence is not proof of a live owner. | Use kernel advisory locking on a held descriptor; pathname is only rendezvous, not ownership. |
| C-7 | US-3 | Thread/process cancellation could leak an authority. | Opaque handle supports protected release; kernel releases authority on process exit. |
| C-8 | US-4 | Copying `Fsio` creates divergent safety implementations. | Move to one minimal implementation and make existing package consume/re-export it. |
| C-9 | US-4 | A package split can still accidentally retain transitive index dependencies. | Add a standalone link/dependency-closure check. |

## Functional Requirements

#### Durable publication

- **FR-001** [US-1]: The library MUST write complete bytes, apply requested permissions, fsync the file, rename it over the target, and fsync the parent directory in that order.
- **FR-002** [US-1]: A successful write MUST attest completion of both file and parent-directory durability operations.
- **FR-003** [US-1]: A failure before successful rename MUST leave the prior target intact and MUST clean its temporary file when it still exists.
- **FR-004** [US-1]: A failure after successful rename MUST raise `Published_but_not_durable` and MUST NOT be reported as unpublished.
- **FR-005** [US-1]: Concurrent writes MUST use distinct, exclusively created temporary paths.

#### Typed safe reads and paths

- **FR-006** [US-2]: The safe read API MUST report `Missing` only for genuine absence of the target under an established safe parent/root.
- **FR-007** [US-2]: The read API MUST distinguish readable bytes, decoder-reported corruption, unsafe path, and other I/O failures.
- **FR-008** [US-2]: Safe-root operations MUST reject escaping paths and MUST NOT silently follow symlinked target components.
- **FR-009** [US-2]: The public contract MUST state the POSIX platform scope and any residual pathname race not eliminated by descriptor-relative operations.

#### Exclusive lifecycle authority

- **FR-010** [US-3]: Lock acquisition MUST return an opaque handle backed by kernel-enforced process exclusion.
- **FR-011** [US-3]: While one live process holds a key lock, another process MUST receive typed contention for that key before it can read-modify-write under authority.
- **FR-012** [US-3]: Locks for different keys MUST be independently acquirable.
- **FR-013** [US-3]: Explicit release and process termination MUST relinquish kernel ownership without interpreting a leftover pathname as a live lock.
- **FR-014** [US-3]: State read/write operations that require lifecycle authority MUST accept the opaque lock handle and reject mismatched target/key authority.

#### Minimal package

- **FR-015** [US-4]: The durable filesystem implementation MUST be available as a separately linkable library/package whose runtime dependencies are limited to OCaml stdlib/Unix.
- **FR-016** [US-4]: The `library_index` package MUST consume or re-export the same implementation rather than keep a divergent copy.
- **FR-017** [US-4]: Existing library-index builds and tests MUST remain green after the split.
- **FR-018** [US-4]: A standalone consumer MUST be able to build/link durable read, lock, and write without the index, SQLite, MCP, TOML, regex, or manifest modules.

## Acceptance Criteria

- AC-1 [US-1 happy path]: Successful replacement observes the exact durability order and publishes complete bytes.
- AC-2 [US-1, C-1]: Directory-sync failure after rename yields `Published_but_not_durable` while preserving the already-published target.
- AC-3 [US-1, C-2]: Concurrent/serial invocations use exclusive distinct temporaries and leave no debris on failure.
- AC-4 [US-2 happy path]: Existing safe target returns bytes/decoded value; absent safe target alone returns `Missing`.
- AC-5 [US-2, C-3/C-5]: Missing parent, permission/I/O failure, and decoder corruption are distinct fail-closed outcomes.
- AC-6 [US-2, C-4]: Symlink/escape fixtures are rejected and the documented containment claim matches the implementation.
- AC-7 [US-3 happy path]: A process holding lock `K` excludes a second process for `K` but not `K2`.
- AC-8 [US-3, C-6/C-7]: Explicit release and holder termination allow later acquisition without stale-file authority.
- AC-9 [US-3]: A handle for another key/target cannot authorize protected state operations.
- AC-10 [US-4 happy path]: Minimal library and tiny consumer build with only stdlib/Unix runtime dependencies.
- AC-11 [US-4, C-8/C-9]: Existing `library_index` consumes the single implementation and its full build/tests stay green.

## Edge Cases

- EC-1 [US-1]: Zero-progress write → fail before publication and clean temporary.
- EC-2 [US-1]: Requested permission change fails → fail before file fsync/rename.
- EC-3 [US-2]: Target vanishes between validation and open → return only the outcome justified by the final safe open, never silently downgrade other errors.
- EC-4 [US-2]: Decoder raises unexpectedly → typed corruption/decoder failure, never `Missing`.
- EC-5 [US-3]: Lock holder is killed → kernel lock releases; successor must still validate durable state.
- EC-6 [US-3]: Same process attempts duplicate acquisition → typed contention or explicitly documented non-reentrancy.
- EC-7 [US-4]: Building the whole repository must not create two modules exporting divergent `atomic_write` logic.

## Runnable Checks

- CHECK-1 [AC-1, AC-2, AC-3]: `dune exec test/test_durable_fs.exe -- test durable-fs atomic-write` → exit 0 with injected pre/post-publication boundaries passing.
- CHECK-2 [AC-4, AC-5, AC-6]: `dune exec test/test_durable_fs.exe -- test durable-fs typed-read-and-paths` → exit 0 for missing/corrupt/I/O/symlink/escape matrix.
- CHECK-3 [AC-7, AC-8, AC-9]: `dune exec test/test_durable_fs.exe -- test durable-fs process-lock` → exit 0 for real subprocess contention, release, termination, and mismatched-handle cases.
- CHECK-4 [AC-10]: `dune build @durable_fs_consumer` → exit 0 and standalone consumer closure contains only durable library plus stdlib/Unix.
- CHECK-5 [AC-11]: `dune build && dune runtest && dune build @fmt` → exit 0 for the complete repository.

## Claims Metadata

```claims
{"record":"claims-header","schema_version":1,"namespace":"durable-fs-minimal","spec_lifecycle":"active"}
{"record":"requirement","id":"FR-001","lifecycle":"draft","external_sources":[],"depends_on":[]}
{"record":"requirement","id":"FR-002","lifecycle":"draft","external_sources":[],"depends_on":["FR-001"]}
{"record":"requirement","id":"FR-003","lifecycle":"draft","external_sources":[],"depends_on":["FR-001"]}
{"record":"requirement","id":"FR-004","lifecycle":"draft","external_sources":[],"depends_on":["FR-001"]}
{"record":"requirement","id":"FR-005","lifecycle":"draft","external_sources":[],"depends_on":["FR-001"]}
{"record":"requirement","id":"FR-006","lifecycle":"draft","external_sources":[],"depends_on":[]}
{"record":"requirement","id":"FR-007","lifecycle":"draft","external_sources":[],"depends_on":["FR-006"]}
{"record":"requirement","id":"FR-008","lifecycle":"draft","external_sources":[],"depends_on":[]}
{"record":"requirement","id":"FR-009","lifecycle":"draft","external_sources":[],"depends_on":["FR-008"]}
{"record":"requirement","id":"FR-010","lifecycle":"draft","external_sources":[],"depends_on":[]}
{"record":"requirement","id":"FR-011","lifecycle":"draft","external_sources":[],"depends_on":["FR-010"]}
{"record":"requirement","id":"FR-012","lifecycle":"draft","external_sources":[],"depends_on":["FR-010"]}
{"record":"requirement","id":"FR-013","lifecycle":"draft","external_sources":[],"depends_on":["FR-010"]}
{"record":"requirement","id":"FR-014","lifecycle":"draft","external_sources":[],"depends_on":["FR-010"]}
{"record":"requirement","id":"FR-015","lifecycle":"draft","external_sources":[],"depends_on":[]}
{"record":"requirement","id":"FR-016","lifecycle":"draft","external_sources":[],"depends_on":["FR-015"]}
{"record":"requirement","id":"FR-017","lifecycle":"draft","external_sources":[],"depends_on":["FR-016"]}
{"record":"requirement","id":"FR-018","lifecycle":"draft","external_sources":[],"depends_on":["FR-015"]}
{"record":"acceptance-criterion","id":"AC-1","for":["FR-001","FR-002"]}
{"record":"acceptance-criterion","id":"AC-2","for":["FR-004"]}
{"record":"acceptance-criterion","id":"AC-3","for":["FR-003","FR-005"]}
{"record":"acceptance-criterion","id":"AC-4","for":["FR-006","FR-007"]}
{"record":"acceptance-criterion","id":"AC-5","for":["FR-006","FR-007"]}
{"record":"acceptance-criterion","id":"AC-6","for":["FR-008","FR-009"]}
{"record":"acceptance-criterion","id":"AC-7","for":["FR-010","FR-011","FR-012"]}
{"record":"acceptance-criterion","id":"AC-8","for":["FR-013"]}
{"record":"acceptance-criterion","id":"AC-9","for":["FR-014"]}
{"record":"acceptance-criterion","id":"AC-10","for":["FR-015","FR-018"]}
{"record":"acceptance-criterion","id":"AC-11","for":["FR-016","FR-017"]}
{"record":"check","id":"CHECK-1","for":["AC-1","AC-2","AC-3"]}
{"record":"check","id":"CHECK-2","for":["AC-4","AC-5","AC-6"]}
{"record":"check","id":"CHECK-3","for":["AC-7","AC-8","AC-9"]}
{"record":"check","id":"CHECK-4","for":["AC-10"]}
{"record":"check","id":"CHECK-5","for":["AC-11"]}
```

## Entities

- `Durable target`: A regular file below an established safe root whose replacement is protected by a matching lock authority.
- `Lock authority`: An opaque live handle backed by a kernel advisory lock and bound to one protected target/key.
- `Published_but_not_durable`: A typed outcome proving rename publication occurred but parent-directory durability was not attested.
- `Missing`: A typed read outcome reserved for genuine absence of the intended target.
- `Corrupt`: Bytes that were read successfully but rejected by the caller-supplied decoder.
- `Safe root`: The directory authority against which containment and no-symlink requirements are enforced.
