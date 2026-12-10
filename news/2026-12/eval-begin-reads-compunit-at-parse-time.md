# A string EVAL's BEGIN reads `$*CU` at parse time

A top-level `BEGIN` of a string `EVAL` that reads `$*CU` or `$*R` used to stay
in the EVAL's BEGIN prologue. The loader refused it ("it reads the
compile-time dynamic `$*CU`"). It now runs while the EVAL's code is parsed, as
the program's own does since #20242 (ADR-20414, #20166). The EVAL's parse marks
its unit as parsing (`UnitParseGuard`). A `BEGIN` it runs gets the unit's
pending `RakuAST::CompUnit`, whose statement list is empty at BEGIN time, and
the parse fills the same object.

```raku
try EVAL q|BEGIN { say $*CU.^name }; 1 +;|;   # RakuAST::CompUnit, then the syntax error
```

This fixed two related gaps that this change exposed:

- Check code that a parse-time `BEGIN` queued with `$*CU.add-check-code` was
  dropped when the unit had no BEGIN prologue and no CHECK phaser left to mark
  its compile phase's end. This happened in the program too:
  `BEGIN { $*CU.add-check-code({ say 'check' }) }; say 'main'` printed only
  `main`. Such a unit now runs its check code before the mainline.
- A pending `$*CU` that the `BEGIN` kept and that nothing read again before
  the check code ran stayed empty. `RunCheckCode` now fills it first, so the
  check code sees the unit's statements. A `$*CU` that is already built is left
  alone, so a CHECK phaser's rewrite is kept.

A tree `EVAL` (`.AST`) still keeps such a `BEGIN` in its prologue.
