# An operator behind the bare name of a routine is a compile-time error

`sub f { 3 }; say f == 3` printed `True`. Rakudo reads a bare name that is no
term as a call, looks for its first argument where the operator stands, and
refuses the program: "Preceding context expects a term, but found infix ==
instead." mutsu now says the same at the same place. Write `f() == 3` for the
comparison.

- This holds for a routine declared before or after its use, an imported one, a
  core one, and a name that nothing declares. `say f = 3`, `my @a = [f = 3]` and
  `Foo = 3` ran silently before.
- `f += 3` and `f != 3` report the prefix that misses its argument, as Rakudo does.
- `sub f { } = 3` and `class C { } = 3` die with `X::Assignment::RO` instead of an
  internal error.
- The errors of `C := 3` and of `f .= new` point at the name and the operator, not
  at the start of the line.
