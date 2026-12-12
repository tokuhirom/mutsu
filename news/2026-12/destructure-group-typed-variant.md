# A destructuring declaration lowers to a typed `Stmt::DestructureGroup`

ADR-21128 slice 4. `my ($a, $b) = RHS` (and its `:=` form) used to lower to a plain
`SyntheticBlock`. Consumers recognized it by its layout: past the predeclared targets, the first
statement was the `@__destructure_tmp__` staging declaration. The expression-position compiler arm,
the elision of the sunk result list, the BEGIN-time split and the statement-modifier rebind each
looked for that layout.

The declaration now lowers to `Stmt::DestructureGroup`, built only by
`ast::signature_decl::destructure_group`. The four consumers match the variant, and the layout
reader `is_destructure_block` is gone. The `synthetic-block-consumers` ratchet drops from 53 to 49.
