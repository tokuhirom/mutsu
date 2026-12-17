# The compiler is its own crate: `mutsu-compiler`

The compiler now lives in `crates/mutsu-compiler` (ADR-22524 slice 3): the AST-to-bytecode
compiler, the TRIR compiler with its peephole and fusion passes (`trir_compile`, which used
to be `trir::compile`), and the three leaf modules beside them (`lexical_builtin_op`,
`outer_frame_vars`, `coverage_log`). It depends on `mutsu-syntax` and `mutsu-core` only, so
it cannot name the evaluator; `mutsu` re-exports its modules under their old paths.

What made the cut possible, the compiler's 170 references to the evaluator going to zero:

- the pure name tables and predicates it read from the runtime (receiver-writing methods,
  `nqp::const::CONTROL_*`, dynamic-variable and enum-value names, `term:<>` and `EXPORT::`
  spellings, the infix-override counter, the fast type names, the pure `nqp::` op table)
  moved down to `mutsu-core`;
- the attribute-op site and TRIR link helpers became inherent methods there;
- constant folding reaches the VM's own operators through `mutsu_core::compile_hooks`, which
  `Interpreter::new` installs; a compiler used on its own just folds less;
- the compiler's tests that need the interpreter moved to `src/compiler_tests/`.

`scripts/check-layer-deps.py` and its baseline are gone: the crate boundary enforces the rule.
The panic-surface, AST-walker, slow-path, magic-key, value-wall, array-write and frame-fixture
checks scan the new crate, and CI's lint and unit-test steps include it.
