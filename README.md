# OAT Compiler

A small but complete compiler for **OAT**, a statically typed object-oriented
language with arrays, structs, strings, and first-class functions. The compiler
is written in OCaml and lowers OAT through a typed LLVMlite IR to x86-64
assembly. It includes dataflow optimizations, three register-allocation modes,
and a 528-test suite.

## Status

| Check | Result |
| --- | --- |
| Clean build | Passes with OCaml 4.13.1 and ocamlbuild 0.16.1 |
| Test suite | **528 / 528 passed** |
| Target | x86-64, System V ABI (macOS and Linux) |

The test harness also exercises the generated assembly by assembling, linking,
and running programs. The checked-in suite is the authoritative correctness
check for the project.

## Features

- Lexing, parsing, and type checking for OAT.
- Lowering from OAT to LLVMlite control-flow graphs.
- Dataflow analysis framework with liveness, alias, and constant propagation
  analyses.
- Optimization passes:
  - dead-code elimination (DCE);
  - constant folding and constant propagation;
  - repeated optimize/analyze passes controlled by `-O1`.
- Three register-allocation strategies:
  - `none`: a simple stack-oriented baseline;
  - `greedy`: interference-graph coloring with spill slots;
  - `better`: a tuned allocator with precolored arguments, callee-saved
    registers, call-aware allocation, and return-load specialization.
- x86-64 code generation with:
  - System V calling convention and stack-argument support;
  - caller/callee-saved register handling;
  - 16-byte stack alignment at call boundaries;
  - globals, strings, arrays, structs, and function pointers;
  - assembly, object-file, and executable output.
- Built-in `--print-ll`, `--print-x86`, `--print-regs`, `--clang`,
  `--execute-x86`, and optimization/analysis switches.
- Apple Silicon support: the backend emits x86-64 assembly, so Darwin builds
  pass `-arch x86_64` when invoking clang.
- Test suite plus a focused regression script for the backend fixes.

## Requirements

- OCaml **4.13.x** (the tested version is 4.13.1).
- `ocamlbuild` and `ocamlfind`.
- Menhir (for `parser.mly` and `ll/llparser.mly`).
- The `num` library.
- `clang` and a linker on `PATH` (used to assemble/link generated code).
- GNU Make or a compatible `make`.

On Debian/Ubuntu, install clang with your package manager. On macOS, install
the Xcode command-line tools; `clang` is included.

## Installation

Using an existing opam switch:

```sh
opam install ocamlbuild menhir num ocamlfind
```

Or create the tested switch from scratch:

```sh
opam switch create oat-compiler 4.13.1
eval "$(opam env)"
opam install ocamlbuild menhir num ocamlfind
```

The repository does not require an `.env` file or any runtime secrets. All
configuration is through compiler flags.

## Build

```sh
make
```

This produces `main.native` (a symlink into `_build/`). The `printanalysis.native`
tool can be built separately:

```sh
make printanalysis.native
```

There is no Dune project. `make` is the canonical build path; the OCaml build
uses `ocamlbuild` so that the LLVMlite/Menhir source layout is preserved.

## Usage

Run the full test suite:

```sh
make test          # prints the suite result
make test-strict   # exits non-zero if any test fails
```

Compile and run an OAT program:

```sh
./main.native -O1 --execute-x86 oatprograms/run1.oat
```

Emit LLVMlite IR and stop after assembly:

```sh
mkdir -p /tmp/oat-output
./main.native -O1 --print-ll -S -op /tmp/oat-output oatprograms/run1.oat
```

Compile an LLVMlite program with the native backend:

```sh
./main.native --print-x86 llprograms/factrect.ll
```

Use clang for lowering/assembly instead of the native backend:

```sh
./main.native --clang llprograms/factrect.ll
```

Inspect register allocation statistics:

```sh
./main.native --print-regs --regalloc better oatprograms/qsort.oat
```

See [docs/cli-reference.md](docs/cli-reference.md) for the complete flag list,
output naming rules, and examples.

### Common flags

| Flag | Meaning |
| --- | --- |
| `-O1` | Enable the optimization pipeline. |
| `--liveness trivial\|dataflow` | Select the liveness analysis. |
| `--regalloc none\|greedy\|better` | Select the register allocator. |
| `--print-ll` | Print LLVMlite IR before code generation. |
| `--print-x86` | Print generated x86-64 assembly. |
| `--print-regs` | Print register-use statistics for generated code. |
| `--clang` | Use clang for LL-to-assembly compilation. |
| `--execute-x86` | Run the linked executable and print its return value. |
| `-S` | Stop after generating `.s` files. |
| `-c` | Stop after generating `.o` files. |
| `-op DIR` | Write generated files to `DIR` (default: `output`). |
| `-o NAME` | Name the linked executable (default: `a.out`). |
| `-v` | Verbose command tracing. |

## Testing

The test suite covers parser and typechecker layer behavior, backend
primitives, analysis correctness, optimizer behavior, register-allocation
correctness, and end-to-end OAT/LLVMlite execution:

```sh
make test
```

Expected final lines:

```text
---------------------------------------------------
Passed: 528/528
Failed: 0/528
```

`make test-strict` wraps the same run and fails the shell if the summary does
not report `Failed: 0/...`. It is the command used by CI.

A small regression suite checks the backend fixes directly:

```sh
make regression
```

It verifies that an `i8` array index produces the correct byte offset and that
dynamic `alloca` storage keeps `%rsp` 16-byte aligned.


### Apple Silicon note

The compiler emits x86-64 assembly. On Apple Silicon, clang defaults to arm64,
so `util/platform.ml` passes `-arch x86_64` to clang. Without that flag, the
assembler reports an architecture mismatch even though the compiler itself
built successfully. The suite passes on macOS arm64 with this setting.

## Configuration

No environment variables, credentials, or external services are required.

- Build configuration lives in `Makefile` and `util/platform.ml`.
- Compiler behavior is controlled by the command-line flags above.
- Generated output defaults to `output/` and `a.out`; both are ignored by Git.
- The only platform-specific code is clang invocation in `util/platform.ml`.

## Project structure

```text
.
├── Makefile                  # build, test, regression, check, archive targets
├── main.ml                   # CLI entry point
├── solver.ml                 # generic dataflow solver (project-authored)
├── alias.ml                  # alias analysis (project-authored)
├── dce.ml                    # dead-code elimination (project-authored)
├── constprop.ml              # constant propagation/folding (project-authored)
├── backend.ml                # x86-64 allocation/codegen (project-authored)
├── analysis.ml               # analysis entry points
├── cfg.ml                    # CFG and dataflow-graph construction
├── liveness.ml               # liveness analysis
├── opt.ml                    # optimization driver
├── registers.ml              # register statistics
├── driver.ml                 # compilation/link/execute driver
├── frontend.ml               # OAT-to-LLVMlite lowering
├── typechecker.ml            # OAT type checker
├── lexer.mll, parser.mly     # OAT lexer/parser
├── testsuite.ml              # main test suite
├── layer_tests.ml            # parser/typechecker/backend layer tests
├── runtime.c                 # OAT runtime support
├── cinterop.c                # LLVMlite/C interop helpers
├── ll/                       # LLVMlite IR, parser, interpreter, utilities
├── x86/                      # x86 assembly model
├── util/                     # platform and assertion utilities
├── compat-programs/          # compatibility test fixtures
├── llprograms/               # LLVMlite test fixtures
├── oatprograms/              # OAT test fixtures
├── tests/regression/         # targeted backend regression tests
├── scripts/                  # test and cleanup helpers
├── docs/                     # architecture, CLI, testing
└── .github/workflows/ci.yml  # clean build + test automation
```

## Architecture

The compiler is intentionally split along the analysis/code-generation
boundary:

1. `lexer.mll` and `parser.mly` produce the OAT AST.
2. `typechecker.ml` checks the AST and resolves types with `tctxt.ml`.
3. `frontend.ml` lowers OAT to LLVMlite (`ll/`).
4. `Opt.optimize` runs constant propagation, DCE, and analysis cleanup.
5. `analysis.ml`, `cfg.ml`, `solver.ml`, `liveness.ml`, `alias.ml`, and
   `constprop.ml` implement the dataflow framework.
6. `backend.ml` lowers LLVMlite to `x86/` and applies the selected liveness and
   register-allocation strategy.
7. `driver.ml` writes assembly, invokes clang to assemble/link, and optionally
   executes the result.

More detail, including the register allocator's constraints and known
limitations, is in [docs/architecture.md](docs/architecture.md).

## Troubleshooting

**`ocamlbuild: command not found`**
Install the build tools with `opam install ocamlbuild menhir num ocamlfind`.

**`No such package: num` or `nums.cmxa` errors**
Install `num` in the active opam switch. The Makefile detects modern OCaml
versions and links `num`; an older OCaml version may use the legacy `nums`
library.

**Apple Silicon: `unknown target triple` or architecture mismatch**
Rebuild after checking `util/platform.ml`. Darwin builds must pass
`-arch x86_64` to clang because the backend emits x86-64 assembly.

**Tests fail after switching branches or editing sources**
Remove stale build products and rebuild:

```sh
make clean
make
make test
```

**`make: *** No rule to make target ...`**
Run commands from the repository root (the directory containing `Makefile`),
not from `ll/`, `x86/`, or `util/`.

**`dune build` fails or hangs**
This project uses ocamlbuild. Use `make`; there is no Dune project.

**A test executable returns a non-zero status**
`make test` is a report-only target. Use `make test-strict` to make failures
fail CI or shell scripts.

