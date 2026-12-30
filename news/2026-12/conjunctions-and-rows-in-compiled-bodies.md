# More of a numeric method stays compiled

Methods and subs that run often are compiled for the kinds of arguments they
get. These shapes used to send such a body back to its frame, on every call:

- `[&&] @a.map(* >= 0)`, `[||] @a`, alone or in a chain of `&&` conditions,
  and `.map` over a Range of integers.
- `.map(*.elems == $n)` over an array of arrays.
- A `.map` block that reads a named parameter (`@g.map(* + $offset)`).
- `my @r = |@x`, and `@a>>.WHICH.join('|')`, which is now one step.
- `for self.rows($x) -> @r { ... }`, a loop over what a call returned.
- `my UInt:D $n = ...`, and `$x += ...` on a variable with a type.
- A call to a method that declares a `sub` in its body.
