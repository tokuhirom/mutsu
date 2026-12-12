# Desugarings are recognised through readers, and a ratchet holds the count

A `Stmt::SyntheticBlock` is the lowering of one source construct into several
statements. Code outside `src/ast` used to work out which construct a block
came from by its shape: a `MarkReadonly` first, a term declaration last, a lone
statement, a `has` declaration first, a declaration followed only by
phasers. Those tests are now reader functions in each desugaring's own
`src/ast` module, next to the code that builds it:
`var_will::is_will_begin_group`, `var_marks::is_term_decl_group`,
`bind_decl::is_readonly_scalar_bind_group`,
`sigilless_decl::is_single_statement_wrapper` and
`decl_compound_assign::is_attribute_initializer_group`. A new
`check-frontend-debt` metric, `synthetic-block-consumers`, counts the code lines
outside `src/ast` that name `SyntheticBlock` other than to build one. Its
ceiling is 122 and may only fall. This is slice 1 of ADR-21128 (#21128).
