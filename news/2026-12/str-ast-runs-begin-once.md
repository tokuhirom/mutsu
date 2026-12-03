# `Str.AST` runs the string's `BEGIN` blocks, once

Rakudo's `Str.AST` compiles the string, and compiling runs its `BEGIN` phasers.
mutsu ran none of them while `.AST` parsed. Instead, a `BEGIN` ran each time the
tree was `EVAL`'d (#18342):

```raku
my $a = Q[BEGIN note "begin ran"; 1].AST; say "done"; $a.EVAL; $a.EVAL;
# rakudo and now mutsu: begin ran / done      (before: done / begin ran / begin ran)
```

Following ADR-18342, a `Str.AST` parse is now a compile-time phase of its own
on the interpreter that calls `.AST`. A unit-level `BEGIN` that the program
parse could run at parse time (ADR-17558) runs as the parser reaches it, in a
nested run inside the caller's frame. A `BEGIN` that dies makes `.AST` throw
`X::Comp::BeginTime`.

The tree keeps the phaser, marked as run with the values it left in the unit's
variables. So `DEPARSE` still shows the `BEGIN` block, and lowering the tree
writes those values instead of running the block again.

Still to come under the same ADR:

- a `BEGIN` that reads the calling scope's lexicals or routines;
- a `BEGIN` nested in a block;
- `CHECK` phasers (#19127);
- class names computed at BEGIN time (#18293).

Each of these still runs when the tree is `EVAL`'d, as before.
