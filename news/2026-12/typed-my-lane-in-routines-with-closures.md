# Typed `my` declarations stay on the fast path in routines with closures

A `my Int $x = ...` whose variable nothing reads by name normally just writes its slot.
Two things knocked every such declaration in a routine off that path and onto the
general one (about 3k instructions each):

- any closure literal in the routine, such as `.sort({ ... })` or `*.amount`;
- a string literal spelled like the variable, such as `@flags.push('overspent')`
  next to `my Int $overspent`.

Both now keep the fast path. A loop with two typed declarations in a routine that
sorts its input runs 12.7% fewer instructions (#17265).
