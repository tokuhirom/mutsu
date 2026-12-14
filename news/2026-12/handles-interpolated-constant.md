# `handles«"{CONST}"»` delegates the method the constant names

An attribute's `handles` word list that interpolates a constant
(`has $.a handles<<"{SUFFIX}">>`) delegated nothing: the expression was
evaluated when the class composed, before the mainline had stored the
constant, so the word came out empty or as the constant's own name (#21992).

Three changes make it see the constant:

- A `handles` expression is compiled with the attribute's other
  declaration-time expressions, in the declaring scope (`CompiledAttrDecl::handle_exprs`),
  and declaration chunks inherit the constants visible at the declaration, as
  a sub body does.
- A class whose `handles` expression reads the unit no longer composes at
  parse time; it registers where the unit runs it.
- A hoisted forward-reference shell skips `handles` expressions; the real
  declaration evaluates them.
