# `Str.AST` runs a `BEGIN` nested in a block, a routine or a class

`Str.AST` already ran a string's top-level `BEGIN`s while it parsed the string
(ADR-18342). A `BEGIN` inside a block, a `sub` or a `class` body waited until
the tree was `EVAL`'d. rakudo runs it when the parser reaches it, like any
other `BEGIN`.

```raku
my @*LOG;
my $ast = Q[class C { BEGIN @*LOG.push("class") }; { BEGIN @*LOG.push("block") }].AST;
say @*LOG;   # [class block] (before: [] until $ast.EVAL)
$ast.EVAL;
say @*LOG;   # [class block]: lowering does not run them again
```

This also fixes two bugs in the top-level case:

- A `BEGIN` after one that already ran during `.AST` waited for `EVAL`:
  `Q[BEGIN @*L.push(1); BEGIN @*L.push(2)].AST` left `[1]`.
- A `BEGIN` read the caller's variable when the string declared its own of the
  same name, if that declaration was not a plain `my`. For example,
  `my Int $x;` in the string still gave the caller's `$x`.

A nested `BEGIN` that reads a variable of the unit or of the caller still runs
at `EVAL` time. That remainder is recorded in `docs/rakudo-divergences.md`
(C17).
