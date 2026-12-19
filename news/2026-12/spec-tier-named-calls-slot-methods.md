# Compiled method bodies pass named arguments, and small methods compile too

Two gaps of the specializing tier (ADR-22739):

- A compiled body handed any call with named arguments, as
  `self.m($x, :f)` or `self.m($x, :f($flag))`, back to the frame. Such a
  call now builds its named Pairs as the frame's call site does and goes
  through the site's call plan like a positional call. A `:$var` argument,
  which hands the callee the variable's container, still leaves the body to
  the frame. `True` and `False` literals compile as well.
- A method the slot frame runs (most small methods, such as
  `method pick(C $a, C $b --> C) { $a }`) was never specialized: its type
  feedback was counted on the slot frame's copy of the body, and the tier
  only looked at the original. A call to such a method from a compiled body
  went from about 13.1k to 9.8k instructions.

The three spec-tier fixtures stay within ±0.2%. Test:
`t/oo/method/method-spec-tier-named-calls.t`.
