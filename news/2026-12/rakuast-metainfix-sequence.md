# The `S` metaoperator is `RakuAST::MetaInfix::Sequence`

`.AST` of `1 S+ 2`, `1 S.. 2` or `1 Sorelse 2` rendered the plain infix, so the
tree lost the metaoperator: `EVAL(Q{(Any Sorelse *.succ)(41)}.AST)` died, while
the source says 42, because the bare `orelse` does not prime its `*` operand the
way the metaoperator does. The view now wraps such an operator in
`RakuAST::MetaInfix::Sequence`, as rakudo does, and the lowering turns the
wrapper back into the sequential form. The node also has its constructor,
`.infix`, `.properties`, `DEPARSE` spelling and the operator queries of the other
`MetaInfix` nodes.

The additive, multiplicative, concatenation, replication, `?|`-family and
`&&`/`||`-family loops now record the `S` they accepted (the word logicals and
the ranges already did). Part of #22668.
