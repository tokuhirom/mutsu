# A loop over a Slip and a variable leaves the variable alone

`for |@l, $p { @r.push($_) }` stored an item of `@l` in `$p`. The loop put each
item back into the variable written at the same position of the list, and a Slip
before it shifts the positions. The same happened after a variable that holds a
Slip and after a call that returns one.
