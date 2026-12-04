# The bytecode's compile-time helpers move below it

`opcode.rs` still reached up into the compiler, the runtime and the VM for
five things that are pure data or pure text scans (#10779). Each now lives in
a leaf module that the bytecode may name:

- **`LexScopeChain`**, the lexical-scope chain a `CompiledCode` carries for
  name resolution at run time. It moves from `compiler::lex_scope` to
  `lex_scope`.
- **`next_role_id`**, which mints a role's id into its declaration plan. It
  moves into `compile_session`, together with the content-addressed session
  it draws from inside a cacheable module compile. The session state itself
  moves from `compiler::compile_session` too.
- **`regex_pattern_is_static`** and **`regex_source_has_indirect_lookup`**.
  When a chunk is finalized, these scans decide whether its regex literals
  can be cached and whether their embedded code looks names up indirectly.
  They move into the new `regex_source_scan`, with the scanners they use:
  `lookaround_keyword`, `pattern_has_code` and `scan_source_names`.

The compiler, the regex engine and the `~~` publish analysis reach the moved
items through re-exports, or name them directly. No behaviour changes.

`opcode.rs` drops from 8 upward references to 3, and the `check-layer-deps`
baseline from 19 to 14. What is left in `opcode.rs` is the two TRIR types a
chunk carries and the `--> spec` definiteness check, which reads the
compiler's enum-value registry.
