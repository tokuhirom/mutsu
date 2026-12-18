# ADR-22620: The compiler prefixes a built-in operator with `LexImportBuiltinOp` only where a `use` in scope may bind it

- **Status**: Accepted (2026-12-18, by tokuhirom, as proposed)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22620](https://github.com/tokuhirom/mutsu/issues/22620)
- **Related**:
  - ADR-8751 stage 2: block-scoped `use` binds a module's built-in operator candidates
    lexically, through the `LexImportBuiltinOp` prefix.
  - [#18211](https://github.com/tokuhirom/mutsu/issues/18211): `OPERATOR_IMPORT_POSSIBLE`, the
    run-time flag that makes a prefix nearly free while no set binds an operator.
  - [ADR-11756](11756-compiled-bytecode-precompilation.md) §2.2: compile inputs are recorded and
    re-asked before a cached compile is reused.
  - [ADR-17558](17558-compile-time-use-loads-in-the-program-interpreter.md): the compile-time loader loads a `use`d
    module when the parser reaches the `use`.
  - [#21074](https://github.com/tokuhirom/mutsu/issues/21074): Raku-Application-Benchmarks.

## 1. Context

### 1.1 What the prefix does and where it is emitted

A module may export `multi infix:<+>(Foo, Foo)`. After `use M`, every `+` in the importing scope
must consider those candidates, and only that scope may. mutsu does this through a prefix op:
the compiler emits `OpCode::LexImportBuiltinOp { chain_idx, name_idx }` in front of the
operator's own op (`Add`, `Concat`, `Index`, ...). At run time the prefix looks up the operator
in the import sets of its chain (`exec_lex_import_builtin_op_site`) and, on a hit, runs the op
with the bound candidates in scope.

The compiler emits the prefix whenever the lexical import chain is non-empty
(`Compiler::lexical_import_chain_idx`). The chain gets a set for every `use` of a non-pragma
module (`use_set_id`, `lexically_importable_module_name`), whatever the module exports. So
after `use JSON::Fast`, a module with no operator exports, every `+`, `*`, `~`, `eq` and `[ ]`
in the rest of the scope carries a prefix.

### 1.2 What the prefix costs

At run time the prefix is cheap. While `OPERATOR_IMPORT_POSSIBLE` is clear it is one load and
a branch, the JIT tier inlines that check (`vm_jit_compile`), and a per-site memo answers a miss.

The cost is elsewhere. No kernel or specialised body scanner admits the opcode: the call
kernel (`vm_kernel_compile`), the method kernels and the JIT site arm, the loop kernels, the
slot and lean method frames, and the map/grep pure bodies. A body with one prefix is refused
by all of them.

Measured on main 2026-12-18 (profiling build, callgrind slope N=2,000 to 12,000, Ir per
iteration, `$s = $p.m($s % 7)` with `method m($y) { $!x * $y + 1 }`):

| program starts with | Ir/iter |
|---|---:|
| nothing | 2,347 |
| `use JSON::Fast;` | 11,233 |
| `use NativeCall;` | 11,668 |

A prototype that stops emitting the prefix for every non-subscript operator
(`MUTSU_PROTO_NO_LEXOP`, branch `proto/22620-no-lexop-prefix`) brings both `use` rows back to
2,370 and 2,422.

### 1.3 Who pays

Every program that `use`s a module, and every module that `use`s another one: the module's
own code is compiled under its own `use`s. On Anton's benchmarks the prototype measured
(warm, one run each, wall seconds unless noted):

| script | main | prototype |
|---|---:|---:|
| 1D-integrals | 23.6 | 21.1 (−10%) |
| Quantile-regression (random data) | 18.1 | 17.0 |
| Classification | 10.4 | 11.0 (noise) |
| Trie-creation, 10..1000 words (callgrind) | 2.319G Ir | 2.308G Ir (−0.4%) |
| Grid-graph-shortest-path, 60x60 (callgrind) | 11.669G Ir | 11.661G Ir (−0.1%) |

The gain is large where the hot code is numeric methods and subs (kernel-eligible bodies) and
small where it is hash and object work. It also restores the kernels for ordinary programs and
modules outside the benchmarks.

## 2. Decision

### D1. A `use` set enters an operator's chain only if the `use` may bind that operator

When the compiler builds the chain for a built-in operator `N` whose candidates bind lexically
(`lexical_builtin_op::binds_lexically`), it keeps a `use` set only if that `use` may bind `N`.
A `use` may bind `N` when:

- its module's exports, as imported with the `use`'s tags, include a routine named `N`; or
- its module has a `sub EXPORT` hook whose returned keys the export scan could not list
  (`collect_export_hook_operator_subs` found no static answer); or
- the `use` carries an argument list that is not a literal list of names; or
- the parse did not have the module's exports: no compile-time load answered
  (`LoadOutcome` other than `Loaded`) and no complete scan exists. This is the fail-closed case.

When no set remains, the compiler emits no prefix, which is what it already does today with an
empty chain. Block operator sets (a block's own `multi infix:<+>`, `block_operator_sets`) and
`LexImportCall` / `LexImportInfix` / `LexImportMeta` keep today's rule unchanged. They are not
part of this decision.

### D2. The question is a recorded compile input

The answer comes from the loaded or scanned exports of the module, not from the AST. A new
`compile_inputs::InputKey::UseBindsOperator { module, tags, name }` records it, as
`BlockImportedVars` does for exported variables. A cached compile (ADR-11756) re-asks it and is
rejected when the module's exports changed. A cached AST with a stale `Stmt::Use::imports`
list therefore cannot leave out a prefix that the current module needs.

### D3. A debug cross-check at the run-time fill

When the run time fills an import set (`lexical_imports.rs`) and the set binds a built-in
operator dispatcher, debug builds check that the compile-time answer for that `use` and name
was "may bind". A mismatch panics with the module, tags and operator name. CI's debug TAP run
then covers every `use` in the suite.

## 3. Consequences

- Code under `use` of a module that exports no built-in operator compiles exactly as code with
  no `use`: every kernel, the JIT site arm and the lean frames apply again.
- Code under `use NativeCall` keeps the prefix on `[ ]` subscripts only, since NativeCall
  exports `postcircumfix:<[ ]>`. Arithmetic is no longer prefixed.
- The run-time path, the JIT's handling of the prefix and `OPERATOR_IMPORT_POSSIBLE` do not
  change.
- Risk: a `use` whose operator exports the compile-time answer misses. D1's fail-closed cases
  and D3's cross-check are the guard. A miss would make `+` ignore an imported candidate inside
  that scope. Rakudo would then call the candidate and mutsu would not, which is a visible
  divergence, not a crash.

## 4. Options considered

- **Run-time per-operator flag (rejected).** Scanners would skip the prefix while a per-name
  "may be bound" bit is clear, and every kernel entry would check the bits of the prefixes it
  skipped. That touches every scanner (call, method, loop, map/grep kernels, slot and lean
  frames, JIT site arm) and adds a guard to every entry. D1 changes one compiler function, and
  every scanner benefits without change.
- **Teach each scanner to accept the prefix (rejected).** Same breadth as above, and each
  scanner then has to reason about lexical operator scope.
- **Do nothing.** The measured gains in §1.3 are modest on the hash- and object-heavy scripts,
  but up to 10% on numeric ones. The 4.8x per-call difference in §1.2 applies to any method or
  sub with arithmetic in any program that loads a module.

## 5. Implementation plan

- **S1**: D1 and D2 for `LexImportBuiltinOp`; the prototype's measurements are reproduced with
  the real rule. The test runs the method loop under `use` of a module with no operator export,
  checks that the loop takes the kernel (a counter, not timing), and checks that a module that
  does export `infix:<+>` still has its candidates honoured in the importing block only.
- **S2**: D3 in debug builds.

Close condition: the §1.2 table's `use JSON::Fast` row is within 5% of the no-`use` row, and the
`use NativeCall` row is within 5% for arithmetic.
