# `succeed` leaves its `when` clause through loops and callbacks

`succeed` inside a loop, a `do`, a `try`, a `.map` or a routine called from
there now ends the innermost `when` or `default` body, as in Rakudo:
`given 1 { when 1 { for 1..2 { succeed 7 }; say "on" } }` no longer prints `on`.
Before, the loop took the signal, and `while 1 { succeed }` in a clause never
ended. A `when` that matches in a loop body still ends only that iteration, and
the iteration's `LEAVE` and `NEXT` phasers now run (#23476).
