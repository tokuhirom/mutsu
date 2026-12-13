# The AST's constants go through one `Literal` type

Part of ADR-21905 (the parser in its own crate), whose D2 makes the AST hold syntax-level
literals instead of runtime values. As the first step, `Expr::Literal` and `Expr::LiteralSrc` now
carry `ast::Literal` instead of `Value`. For now `Literal` is a transparent newtype over `Value`
that dereferences to it, so every reader is unchanged and the layout, serialization and run time
are identical; the ~1,400 places that build a literal now go through `Literal::from`. Later steps
change its representation to a value-free enum and move host-built values to their own variant.
