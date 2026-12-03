# Command-line reference

`main.native` compiles OAT (`.oat`) and LLVMlite (`.ll`) files. It can also link
prebuilt `.o` or `.c` files. By default it writes generated files to `output/`
and links an executable named `a.out`.

```sh
./main.native [options] <files...>
```

Run `./main.native --help` for the authoritative list from the current binary.

## Test mode

```sh
./main.native --test
```

Runs the test suite and ignores file arguments. On Linux, the
`-linux` flag is accepted for compatibility; the driver also detects the
platform automatically. `make test` and `make test-strict` wrap this command.

## Compilation modes

| Command | Result |
| --- | --- |
| `./main.native foo.ll` | Compiles to `output/foo.s`, assembles, links `a.out`. |
| `./main.native foo.oat` | Type-checks, lowers to LLVMlite, then compiles/link. |
| `./main.native -S foo.ll` | Stops after `output/foo.s`. |
| `./main.native -c foo.ll` | Stops after `output/foo.o`. |
| `./main.native --clang foo.ll` | Uses clang for LL-to-assembly instead of the native compiler backend. |
| `./main.native --execute-x86 foo.oat` | Runs the linked executable and prints its return value. |

When a file name already exists in the output directory, the driver generates
`foo_1.s`, `foo_2.s`, and so on rather than overwriting earlier runs.

## Output paths

```sh
./main.native -op build -o demo --execute-x86 oatprograms/run1.oat
```

- `-op DIR` sets the output directory (default: `output`).
- `-o NAME` sets the linked executable name (default: `a.out`).

Create a custom output directory before using `-op` (the driver creates only the
default `output/` directory at startup).

## Optimization and analysis

```sh
./main.native -O1 --liveness dataflow --regalloc better \
  --print-regs --print-ll --print-x86 oatprograms/qsort.oat
```

| Flag | Values | Purpose |
| --- | --- | --- |
| `-O1` | flag | Run the optimization pipeline (constprop + DCE). |
| `--liveness` | `trivial`, `dataflow` | Select the liveness implementation. |
| `--regalloc` | `none`, `greedy`, `better` | Select the register allocator. |
| `--print-ll` | flag | Print LLVMlite IR. |
| `--print-x86` | flag | Print generated assembly. |
| `--print-regs` | flag | Print register-use histogram and instruction count. |

`--regalloc better` is the allocator used by the quality tests; `greedy` is the
simpler interference-coloring baseline, and `none` keeps values in stack slots.

## Debugging flags

| Flag | Purpose |
| --- | --- |
| `-v` | Print platform, commands, and per-phase progress. |
| `--clang` | Compile via clang rather than the native compiler backend. |
| `--execute-x86` | Execute the linked program and report its exit status. |

The legacy README mentioned `--simulate-x86`; the current `main.ml` does not
expose that flag. Use `--execute-x86` for native execution, or the test harness
for the reference interpreter used by analysis tests.

## Examples

Compile and execute a small OAT program:

```sh
./main.native -O1 --execute-x86 oatprograms/run1.oat
```

Inspect the optimized LLVMlite IR for an LLVMlite fixture:

```sh
./main.native -O1 --print-ll -S llprograms/factrect.ll
```

Run with the `better` allocator and inspect the generated assembly:

```sh
./main.native --regalloc better --print-x86 -S llprograms/alloca2.ll
```

Build the analysis-oriented executable:

```sh
make printanalysis.native
./printanalysis.native --help
```

## Exit behavior

- Compilation errors are reported by the driver and usually terminate with an
  exception message and non-zero status.
- `--test` reports the suite summary; use `make test-strict` if you need a
  non-zero status on test failure.
- `--execute-x86` prints the native program's return value.
