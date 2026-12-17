# `Value`, the bytecode, `Env` and the GC are their own crate: `mutsu-core`

The layer below the compiler now lives in `crates/mutsu-core` (ADR-22524 slices 1 and 2):
`Value` and the containers, the bytecode (`opcode`), `Env` and its tiers, the GC, the
precompilation codec, the profiler's data side and the leaf tables they read, 52 modules in
all. It depends on `mutsu-syntax` and not on the compiler or the evaluator. `mutsu` re-exports
its modules under their old paths, so `crate::value::Value` still names the same type.

What made the cut possible:

- the last upward references in the core files went down: the missing-parameter defaults,
  the call-argument kinds, the poll state byte, the JIT switch, the routine frame record and
  the precompilation version stamp moved below, and the compiled-routine adapter takes the
  runtime's named-argument fill as a function pointer;
- the 26 `impl` blocks the evaluator wrote on core types became extension traits (an inherent
  method must live in its type's crate); callers import them from `crate::core_ext`;
- the core tests that build an interpreter or a compiler moved to `src/core_tests/`.

The compiler now enforces the core boundary, so `scripts/check-layer-deps.py` counts the next
one instead: references from the compiler (`src/compiler/` and three leaf files) to the
evaluator, 170 today, which have to reach zero before the compiler moves to its own crate.

The panic-surface, AST-walker, slow-path, magic-key, value-wall, array-write and frame-fixture
checks scan the new crate, CI's lint, unit-test and Miri steps include it, and the
`gc-value` and `wasm-e2e` path filters point at its files.
