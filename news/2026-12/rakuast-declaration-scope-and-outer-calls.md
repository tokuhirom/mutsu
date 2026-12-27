# RakuAST declarations answer `is-lexical`, and calls on outer types keep their shape

Three differences from rakudo 2026.12 in the trees `Str.AST` hands out (#24929):

- `resolution` of a lookup that resolves to nothing (`$*x`, `Foo::Bar()`, a node
  built by hand) dies with rakudo's "This element has not been resolved. Type:
  RakuAST::Var::Dynamic", where it answered Nil. `is-resolved` asks first.
- Every declaration has `is-lexical`, and the declarations nobody wrote (a name
  of the calling scope, an enum's member, `$?CLASS`) have `scope` and
  `default-scope`. The sigilless names `my \y` and `sub f(\z)` make, and a type
  capture `::T`, are now found as declarations.
- `'R[Int]'.AST` with a role `R` of the calling scope is a
  `Type::Parameterized`, `'K()'.AST` and `'K(Int)'.AST` with a type `K` a
  `Type::Coercion`, and `'K(1)'.AST` and `'O::c()'.AST` a `Call::Term` on the
  name. They were element accesses and calls of a routine.
