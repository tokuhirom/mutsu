# List operators of your own, and objects where a list is read

- `[\foo]`, `.reduce` and `.produce` call an operator declared `is assoc<list>`
  with all operands at once, and `R` turns a declared right-associative operator
  around as it does a built-in one.
- `f(|$object)` hands an `Iterable` object to a slurpy parameter as its elements,
  `.classify` and `.categorize` read its elements, and `sort($object)` and
  `reverse($object)` take it as Rakudo does: a `Positional` one as the list, any
  other one in a `$` as one value.
- A `:my` variable of a token may have the name of a read-only parameter around
  the token.
- `G.parse(1, 2)` is refused, `[+] $real-object` is that object, and
  `@native[0, 1]` is a `List`.
