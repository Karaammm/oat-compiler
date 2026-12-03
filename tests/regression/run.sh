#!/usr/bin/env bash
# Backend-focused regression checks for the OAT compiler.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT"

if [[ ! -x ./main.native ]]; then
  echo "main.native is missing; run 'make main.native' first" >&2
  exit 1
fi

TMP="$(mktemp -d "${TMPDIR:-/tmp}/oat-regression.XXXXXX")"
trap 'rm -rf "$TMP"' EXIT

mkdir -p "$TMP/out"

# Keep the compiler's default output directory out of the repository: run from
# a temporary working directory and use absolute fixture paths.
cd "$TMP"

"$ROOT/main.native" -S -op "$TMP/out" "$ROOT/tests/regression/i8_gep.ll" >"$TMP/i8.log" 2>&1
"$ROOT/main.native" -S -op "$TMP/out" "$ROOT/tests/regression/alloca_alignment.ll" >"$TMP/alloca.log" 2>&1

I8_ASM="$(find "$TMP/out" -name 'i8_gep*.s' | sort | tail -n 1)"
ALLOCA_ASM="$(find "$TMP/out" -name 'alloca_alignment*.s' | sort | tail -n 1)"

if [[ -z "$I8_ASM" || -z "$ALLOCA_ASM" ]]; then
  echo "regression fixtures did not produce assembly" >&2
  cat "$TMP/i8.log" "$TMP/alloca.log" >&2
  exit 1
fi

# An [N x i8] GEP by 3 must add 3 bytes, not 3 target words.
if ! grep -Eq 'addq[[:space:]]+\$3, %rax' "$I8_ASM"; then
  echo "i8 GEP regression: expected an addq $3 byte offset" >&2
  sed -n '1,80p' "$I8_ASM" >&2
  exit 1
fi

# Dynamic allocation must reserve a 16-byte multiple so %rsp stays aligned.
if ! grep -Eq 'subq[[:space:]]+\$16, %rsp' "$ALLOCA_ASM"; then
  echo "alloca alignment regression: expected subq $16, %rsp" >&2
  sed -n '1,80p' "$ALLOCA_ASM" >&2
  exit 1
fi

echo "regression tests passed"
