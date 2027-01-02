# `.map({ ... }).toggle(* > 0)` is faster

A `* > 0` handed to `.toggle` after a `.map` that returns its `$_` went
through the general call for each element. It takes the short one now.
