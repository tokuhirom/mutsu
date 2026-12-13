# A sigilless term declaration lowers to a typed `Stmt::TermDeclGroup`

ADR-21128 slice 6. `my \x = 5` and `my \x .= new` lowered to a one-statement plain
`SyntheticBlock`. The expression-position compiler arm recognized it as a sequence ending in a term
declaration (`is_term_decl_group`). The sigilless predeclaration scan recognized it as a
one-statement sequence.

The declaration now lowers to `Stmt::TermDeclGroup`, built only by
`ast::sigilless_decl::term_decl_group`. Those consumers, the phaser flattening and the pointy topic
mark match the variant. A sigilless declaration that binds a container is still a `BindGroup`.
The `synthetic-block-consumers` ratchet drops from 40 to 36.
