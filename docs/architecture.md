# Architecture

## Pipeline

```text
OAT source
   │
   ├─ lexer.mll / parser.mly ───────────────► AST
   │
   ├─ typechecker.ml / tctxt.ml ────────────► typed AST
   │
   ├─ frontend.ml ──────────────────────────► LLVMlite CFG
   │                                           (ll/ll.ml)
   ├─ opt.ml
   │    ├─ constprop.ml + solver.ml
   │    └─ dce.ml + liveness.ml + alias.ml
   │
   ├─ backend.ml
   │    ├─ liveness selection
   │    ├─ register allocation (none | greedy | better)
   │    └─ x86-64 lowering
   │
   └─ x86/x86.ml ───────────────────────────► .s
                                               │
                                               ├─ clang -c ─► .o
                                               └─ clang ────► executable
```


## Dataflow framework

`solver.ml` exposes a generic monotone dataflow solver over a graph signature.
`cfg.ml` adapts an LLVMlite control-flow graph into that signature. The solver
iterates worklists until facts stabilize; analyses supply:

- a lattice and equality/ordering operation;
- a flow function for instructions and terminators;
- an initial fact and a merge operation.

Liveness is a backward analysis over sets of UIDs. Alias analysis tracks whether
each UID is a unique stack slot, a may-alias pointer, or not a pointer in scope.
Constant propagation tracks `NonConst`, `Const i`, and `UndefConst` values.

## Optimization passes

`-O1` enables:

1. **constant propagation/folding** using the constant-propagation analysis;
2. **dead-code elimination** using liveness and alias facts;
3. cleanup/repetition until the optimization driver reaches a fixed point.

Calls are never removed because they may have side effects. Stores are retained
when the destination is live or may be aliased. Other instructions are removed
when their result is not live.

## Register allocation

`backend.ml` provides three strategies selected with `--regalloc`:

- **none** — keeps values in stack slots and uses registers only as scratch
  space. Useful as a correctness baseline.
- **greedy** — builds an interference graph, assigns colors greedily, and spills
  when no register is available.
- **better** — a tuned allocator used for the quality tests. It precolors
  incoming arguments, tracks call weights, reserves callee-saved registers,
  handles function-pointer calls, and specializes return-value loads.

All strategies use the System V AMD64 calling convention:

- arguments 1–6: `%rdi`, `%rsi`, `%rdx`, `%rcx`, `%r8`, `%r9`;
- additional arguments: stack slots at positive offsets from `%rbp`;
- return value: `%rax`;
- callee-saved registers are saved/restored in the prologue/epilogue;
- `%rsp` is kept 16-byte aligned at call boundaries.

Dynamic `alloca` storage is aligned to 16 bytes. The fixed frame is also rounded
to 16 bytes. This matters for calls made after a dynamic allocation and for the
ABI's stack-alignment requirement.

### Known limitations

- Correctness claims are limited to the checked-in suite.
- OAT array initialization emits runtime `alloca` instructions near the
  initialization expression. Hoisting them to the entry block was evaluated but
  reverted because it regressed the compatibility suite's `run42`
  register-allocation quality score. The behavior is preserved to keep the
  test suite's expected allocator quality.
- The target is x86-64 System V only. There is no ARM backend.
- The compiler is a compact project-scale implementation: there is no instruction
  scheduler, advanced loop optimizer, or full LLVM feature set.
- `ll/ll-original.ml` and `x86/testX86.ml` are reference/legacy scaffolding and
  are not part of the normal build path.

## Error handling

The driver raises `Platform.PlatformError` when clang fails and reports parse
errors with source ranges for OAT input. The test harness catches per-test
failures, records them, and prints a summary. `scripts/run-tests.sh` adds a
strict shell exit status for CI.
