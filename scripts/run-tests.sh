#!/usr/bin/env bash
# Run the test suite and fail if any test fails.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

if [[ ! -x ./main.native ]]; then
  echo "main.native is missing; run 'make main.native' first" >&2
  exit 1
fi

LOG="$(mktemp "${TMPDIR:-/tmp}/oat-test-suite.XXXXXX")"
trap 'rm -f "$LOG"' EXIT

set +e
./main.native --test >"$LOG" 2>&1
STATUS=$?
set -e

if [[ $STATUS -ne 0 ]]; then
  cat "$LOG"
  echo "test suite crashed with exit status $STATUS" >&2
  exit "$STATUS"
fi

if ! grep -q '^Failed: 0/' "$LOG"; then
  cat "$LOG"
  echo "test suite reported failures (expected 'Failed: 0/...')" >&2
  exit 1
fi

tail -n 8 "$LOG"
