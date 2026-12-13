# `while my $x { }` lowers to a typed `Stmt::LoopCondDeclGroup`

ADR-21128 slice 8. A `while`/`until` loop whose condition is a bare declaration with no
initializer hoists the declaration out of the loop. The pair used to be a plain `SyntheticBlock`,
and the supply lowering recognized it by its `[VarDecl, While]` shape to place a `CLOSE`
registration between the two.

The pair now lowers to `Stmt::LoopCondDeclGroup`, built only by `ast::loop_cond_decl::expand`,
and the supply lowering matches the variant.
The `synthetic-block-consumers` ratchet drops from 35 to 34.
