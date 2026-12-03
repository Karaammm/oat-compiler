#!/usr/bin/env bash
# Remove generated artifacts from the public working tree.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"

rm -rf "$ROOT/_build" "$ROOT/output" "$ROOT/__MACOSX"
rm -f "$ROOT"/*.native "$ROOT"/*.byte "$ROOT/a.out"
rm -f "$ROOT/oat-compiler-src.zip" "$ROOT"/*.tar.gz

find "$ROOT" -name '.DS_Store' -type f -delete 2>/dev/null || true
find "$ROOT" -name '*.log' -type f -delete 2>/dev/null || true

echo "removed generated artifacts from $ROOT"
