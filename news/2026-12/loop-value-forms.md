# Loops that give values, loop labels and primed conditions follow Rakudo

- `Seq.from-loop` runs its body only when a value is asked for, in every form.
  A Slip the body answers gives each of its elements, and `:until` and
  `:pass-condition` are taken.
- `(repeat -> $x { ... } while COND)` is accepted as a term.
- `(while 1 { ... })`, `(until 0 { ... })` and `(repeat { ... } while 1)` are
  lazy: assigning one to an array runs no turn until an element is read.
- `until * == 3` and `unless * == 3` do not run their body. The condition is a
  `WhateverCode`, which is true; it used to be negated from the inside.
- A label declared twice in one scope, or named like a type or constant of its
  scope, is `X::Redeclaration`. It used to be accepted, or refused at run time
  only.
- `LABEL: hyper for`, `LABEL: race for` and `LABEL: lazy for` give the loop its
  label, so `next LABEL` finds it.
- `for (L: 1; 2; 3) { }` is a loop over a semicolon list, no C-style loop.
- `next LABEL` inside loops of which none has the label is a catchable
  `X::ControlFlow` ("labeled next without loop construct"). It used to end the
  program with a bare "Runtime error: X::ControlFlow".
