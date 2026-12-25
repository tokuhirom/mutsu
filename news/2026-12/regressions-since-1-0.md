# Programs that v1.0.0 ran correctly do so again

- A shaped array takes rows made by `.map(...).List`, and `.splice` takes an
  offset and a size slipped from such a list, instead of losing the values.
- `sprintf` and `.fmt` format a number that has a role mixed in.
- A junction in a variable is a `Mu` whatever its truth value is, and
  `$(Int).defined` is `False`.
- `0xↂ` is refused: a number that is no hexadecimal digit does not end the
  literal.
- `return` in a `LEAVE` does not replace a return that is on its way to a
  routine further out.
- A List that an `EVAL` returns can use the subs, the operators and the imports
  of its unit.
- `%h{**}` finds the leaves of a hash whose values were read by a `.map`.
- `{ ... $^x ... } given V` (also `with`, `without`, `if`, `unless`) binds the
  placeholder to `V` and evaluates `V` once; `unless` and `else` blocks get the
  tested value, not its negation.
