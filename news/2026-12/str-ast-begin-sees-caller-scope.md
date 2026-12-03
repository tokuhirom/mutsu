# A `Str.AST` `BEGIN` sees the calling scope

The compunit that `Str.AST` compiles has the scope that called it as its outer
scope (ADR-18342 D2). Since #20075, the string's unit-level `BEGIN`s run while
`.AST` parses, but only those that reached nothing beyond core names. Now a
`BEGIN` that calls the caller's routines, or reads or writes its variables, runs
there too:

```raku
sub twice($v) { $v * 2 }
my $n = 3;
Q[BEGIN note twice($n)].AST;   # 6, while .AST parses
Q[BEGIN $n = 4].AST; say $n;   # 4
```

A variable that lives only in the caller frame's slot is published by name for
the `BEGIN`'s run, and its value goes back into the slot afterwards.

A name the string declares itself, ahead of the `BEGIN`, still wins over the
caller's. Such a `BEGIN` keeps running when the tree is `EVAL`'d.

Rakudo reads a caller lexical that its optimizer lowered away as a
`Rakudo::Internals::LoweredAwayLexical` type object. mutsu does not copy that,
by the maintainer's decision recorded in ADR-18342 and
`docs/rakudo-divergences.md` C16.
