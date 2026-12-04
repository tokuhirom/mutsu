# A `Str.AST` `BEGIN` nested in a block runs while parsing, even when it touches variables

`Str.AST` ran a nested `BEGIN` while it parsed the string only when the
`BEGIN` read and wrote no variable. One that did waited until the tree was
`EVAL`'d (divergence C17). rakudo runs it when the parser reaches it, against
each variable's BEGIN-time value.

```raku
my @*L;
Q[my $x = 5; { BEGIN @*L.push($x // "undef") }].AST;
say @*L;                                                # [undef] (before: [] until EVAL)
Q[sub f(Int $p) { BEGIN @*L.push($p.raku) }].AST;
say @*L;                                                # [undef Int]
Q[sub g { my $w; BEGIN $w = 6; $w++; $w }; say g(), g()].AST.EVAL;   # 77
```

The parser now keeps, for every scope, the variables its declarations
introduce and the parameters its body binds (ADR-18342 amendment 1, option
A). This includes a `my` inside an expression (`if my $x = ...`) and the
parameters of a `sub`, a method or a pointy block. Over that table, a nested
`BEGIN` reaches:

- a plain `my` variable of an enclosing scope, through a parse-time copy that
  starts undefined or from what an earlier `BEGIN` left;
- a parameter, as its type object (what it writes there is not kept: the call
  binds the parameter);
- a variable of the scope that called `.AST`, unless the string declares or
  binds the same name around the `BEGIN`.

What it writes is recorded on the tree. When the tree is lowered, the `BEGIN`
is replayed as a `BEGIN` of assignments where it stood. ADR-0134's lifting
makes that the variable's static value, so every entry of its scope starts
from it, as on rakudo. The program's parse keeps the same table (amendment 1,
question 2), though its nested `BEGIN`s still run in the BEGIN-time prologue.

A `BEGIN` that ran while the string was parsed also keeps the value it gave:
the replay ends with it, so `{ BEGIN 42 }` still gives `42` where it stood.
A `BEGIN` in a package body that reads `$*PACKAGE` waits for the compile that
binds it.
