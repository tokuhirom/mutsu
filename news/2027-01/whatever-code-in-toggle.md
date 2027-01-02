# `my @r = @a.map({ ... }).toggle(* > 0)` in a routine is faster

A `* > 0` handed to `.toggle` after a `.map` went through the general call for
each element when a routine assigned the result to an array. It takes the short
one now, about half the instructions.
