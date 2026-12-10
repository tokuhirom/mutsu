# A `Str.AST` unit's BEGIN reads `$*CU` while `.AST` parses it

A top-level `BEGIN` of a `Str.AST` unit that reads `$*CU` (or `$*R`) now runs
while `.AST` parses the unit, as the program's and a string `EVAL`'s already
did (#20953, part of the ADR-20414 campaign #20166). Before, the loader
declined it, and it ran only when the returned tree was `EVAL`ed.

- While `.AST` compiles the source, the source is a unit of its own: a
  parse-time `BEGIN` reads its pending compunit, which holds the unit's
  statements once the parse ends.
- The check code such a `BEGIN` (or a `CHECK` phaser) queues with
  `$*CU.add-check-code` runs at the end of the `.AST` compile, after the
  unit's `CHECK` phasers, so `EVAL` of the tree runs neither again:

  ```raku
  my @log;
  my $ast = Q|BEGIN { @log.push("begin"); $*CU.add-check-code({ @log.push("check") }) }; @log.push("main");|.AST;
  @log.push("after-AST");
  EVAL $ast;
  say @log;   # [begin check after-AST main], as on rakudo
  ```

- `Str.AST(:compunit)` and `Str.AST($slang)` run their unit's `CHECK`
  phasers at `.AST` time too; before, only a plain `.AST` did.

This clears the last two kept BEGINs of `t/lang/eval-add-check-code.t`.
Found on the way: a closure made in such a `BEGIN` does not write back to a
scalar of the calling scope (#20960).
