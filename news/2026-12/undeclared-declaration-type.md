# A declaration typed by an undeclared name stops the compile

- `my Foo $x`, `my Foo @x`, `has Foo $.x`, `my $x of Foo` and `my %h{Foo}`,
  where nothing declares `Foo`, are refused before the program runs, as in
  rakudo, also in a block or routine that never runs, in `EVAL` and in
  `Str.AST`. mutsu refused some when they ran and accepted the others (#23416).
- A type declared further down, a `my class` of a block that ended, and a class
  of a package named without its package are not declared at such a declaration.
- The type of a block, method or role parameter (`-> Foo $x { }`,
  `method m(Foo $x) { }`) and of a method's `--> Foo` is checked as a sub's is.
- `my CORE::Int $x` declares an `Int`, and a type capture in a nested signature,
  `sub f(@a (::T $x)) { my T $y }`, is bound for the body.
