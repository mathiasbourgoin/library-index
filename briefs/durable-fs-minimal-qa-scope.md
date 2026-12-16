# QA Scope — durable-fs-minimal

Run all five `CHECK-N` commands from `specs/durable-fs-minimal.md`, then `dune build`, `dune runtest`, and `dune build @fmt`. Independently validate the subprocess lock matrix, typed read/path matrix, fault injection order, standalone dependency closure, installed public API, and compatibility façade. Verify the documentation makes no Windows or descriptor-relative guarantee beyond evidence.
