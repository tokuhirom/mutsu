# Imports and variables in a class body's blocks, `temp` of a package's array, and forms that Selkie uses

A method sees what the blocks around it in the class body bind, also when the program has a name of
its own like it (#26165):

- `class C { { use M; method m { $n, K, peek } } }` answers M's exports. That includes the values of
  an `EXPORT` hook, in a class, a role and a module.
- The same holds for a `my` variable, a `sub` and a constant of such a block when the class itself is
  written in a block: `my $n = 7; { class C { { my $n = 1; method m { $n } } }; say C.m }` printed 7.
- `my $n = 7; { class C { { use M } } }; say $n` printed the `$n` of M from there on. So did a
  variable of the block that one of its subs reads.

`temp @v` and `temp %v` in a routine of a package give back that package's variable and leave one of
the same name in the program or in another module alone. The last release but one broke that.

Found with Selkie's test suite (#26116):

- A method with a phaser (`LEAVE`, `CATCH`, ...) that ends in a call with a named argument answered
  `Nil`.
- `nqp::assign` takes an attribute (`nqp::getattr(...)`) or an element as its target, and
  `nqp::getattr` reads the halves of a `Rat`.
- `UNIT::<EXPORT>`, `&UNIT::EXPORT::DEFAULT::f` and the word `EXPORT` inside `sub EXPORT` name the
  unit's `EXPORT` package.
- `.clone(cards => $seq)` lists the `Seq` in `$seq` for an `@.cards`.
- `Failure.new($!fault)` keeps the exception in the attribute and does not wrap it in another one.
