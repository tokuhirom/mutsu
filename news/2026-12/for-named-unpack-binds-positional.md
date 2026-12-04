# A pointy block's `:@x` / `:value(@v)` binds its value

A pointy block's named sub-signature parameters are lowered to declarations when the
block is parsed. The `@` ones assigned: `my @v = $pair.value.list`. Rakudo binds them
as signature parameters, and the difference showed in two ways:

- **Aliasing.** `for %h.pairs -> (:value(@v)) { @v.push(3) }` did not reach the
  hash's Array. The binding aliases it now.
- **The Positional check.** A value that is not Positional (`a => 5`) became a
  one-element array. It now fails the bind with `expected Positional but got Int (5)`.

A Seq still binds through the `@$` contextualizer, so unpacking the same Seq twice
still works.

One difference remains: rakudo's message names the parameter
(`Type check failed in binding to parameter '@v'`), and mutsu's names none.
