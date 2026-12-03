# Testing

## Quick start

```sh
make test          # report-only run of the test suite
make test-strict   # fail the shell if any test fails
make regression    # focused backend regression checks
make check         # test-strict + regression
```

The suite is run by `main.native --test` and covers:

- parser layer: constants, expressions, statements, and programs;
- typechecker layer: subtyping rules, valid programs, and rejected programs;
- backend primitives: `size_ty` and `arg_loc`;
- solver/liveness analysis;
- alias analysis;
- DCE optimization;
- constant-propagation analysis;
- constant folding/propagation optimization;
- LLVMlite register-allocation correctness;
- OAT register-allocation correctness and quality;
- end-to-end OAT/LLVMlite execution.

Expected summary:

```text
Passed: 528/528
Failed: 0/528
```

## Why a strict wrapper?

The test harness prints a summary but exits successfully even when individual
tests fail. `scripts/run-tests.sh` captures the output, checks for
`Failed: 0/...`, prints the tail of the log, and returns a non-zero status on
failure. CI uses `make test-strict`.

## Regression suite

`tests/regression/run.sh` checks the backend fixes directly without requiring a
full native execution:

1. `i8_gep.ll` verifies that indexing a `[N x i8]` global by 3 emits a byte
   offset of 3, not 0.
2. `alloca_alignment.ll` verifies that dynamic `alloca` reserves a 16-byte
   aligned amount of stack space.

The script writes its temporary output under a fresh `mktemp` directory and
cleans it on exit. It is intended as a fast guard for changes to `backend.ml`.

## Platform notes

- **macOS arm64:** the backend emits x86-64 assembly and `util/platform.ml`
  passes `-arch x86_64` to clang. Without it, assembling fails with an
  architecture mismatch.
- **Linux x86-64:** CI installs OCaml 4.13.1, ocamlbuild, Menhir, Num, and
  clang, then runs `make check`.
- **Stale builds:** ocamlbuild caches modules in `_build/`; run `make clean`
  after moving the repository or changing compiler flags.

## Adding a fixture

Put test programs under `tests/regression/` and invoke them from `run.sh`.
Keep fixtures small and deterministic. For full-suite tests, add cases to the
appropriate test list; `testsuite.ml` and the `*programs/` directories are
provided fixtures, so avoid editing them unless you are intentionally updating
the harness.

## Debugging a failure

```sh
make clean
make
./main.native --test
```

Then inspect:

- `output/` for generated `.ll`, `.s`, and `.o` files;
- `make regression` for backend-specific checks;
- `./main.native --print-ll -S <fixture>` for the lowered IR;
- `./main.native --print-x86 -S <fixture>` for generated assembly.
