# A `.=` declaration lowers to a typed `Stmt::MethodAssignGroup`

ADR-21128 slice 7. `my T $x .= new` used to lower to a plain `SyntheticBlock`. Two readers
recognized it by its shape: `declared_one_by_one`, which matched any block of one declaration,
and the statement-modifier split.

The declaration now lowers to `Stmt::MethodAssignGroup`, built only by
`ast::method_assign_decl::expand`. Both readers match the variant. `src/ast` no longer reads a
plain sequence by its contents.
The `synthetic-block-consumers` ratchet drops from 36 to 35.
