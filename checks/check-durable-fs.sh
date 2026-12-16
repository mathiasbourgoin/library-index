#!/bin/sh
set -eu

case "${1-}" in
  atomic-write) group='atomic-write' ;;
  typed-read-and-paths) group='typed-read-and-paths' ;;
  process-lock) group='process-lock' ;;
  *) echo "usage: $0 atomic-write|typed-read-and-paths|process-lock" >&2; exit 2 ;;
esac

set +e
dune exec test/test_durable_fs.exe -- test "$group"
status=$?
set -e

case "$status" in
  0) exit 0 ;;
  1) exit 1 ;;
  *) exit 2 ;;
esac
