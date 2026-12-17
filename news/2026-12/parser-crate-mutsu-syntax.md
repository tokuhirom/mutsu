# The parser is its own crate: `mutsu-syntax`

The tokenizer, the parser and the RakuAST frontend now live in `crates/mutsu-syntax`
(ADR-21905 slice 8), which does not depend on the interpreter. `mutsu` depends on it,
re-exports its modules under their old paths, and installs its runtime services (signature
and label objects, compile-error values, the object model of RakuAST nodes, the precompilation
version stamp) through the crate's hook tables. The compiler now enforces the boundary the
`syntax-boundary` ratchet used to count, so that ratchet and its baseline are gone.

An external tool such as cccc (#20734) links only `mutsu-syntax` and calls:

- `mutsu_syntax::parse(source, &ParseOptions::default())`: the RakuAST tree Rakudo's `Str.AST`
  builds, read without running anything (no `BEGIN`, no `use`d module), with a recovering
  fallback that keeps the readable statements of a file with errors and lists the errors;
- `mutsu_syntax::walk` over the nodes;
- `Parsed::to_json`: each node as the constructor call Rakudo's `.AST.raku` writes for it, with
  `line`/`from`/`to` (the shape of #20733).

Without an interpreter, `parse` installs a minimal object model of its own, so a node's
`RakuAST::Origin` still carries its position. The internal AST and every other module stay
`pub` only for `mutsu` and are hidden from the documentation. `cargo run -p mutsu-syntax
--example rakuast_json -- FILE` prints a file's tree.

The panic-surface, AST-walker, slow-path, frontend-debt and magic-key checks scan the new crate
too, and CI's lint and unit-test steps include it.
