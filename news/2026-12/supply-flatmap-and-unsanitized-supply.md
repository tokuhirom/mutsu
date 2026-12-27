# `Supply.flatmap`, `Supplier.unsanitized-supply` and `Proc::Async.args`

- `.flatmap` on a `Supply` answers a `Supply`, `.slice` its values, and
  `.serial` a `Bool`.
- `Supplier.unsanitized-supply`, and `.args`, `.enc` and `.translate-nl` of a
  `Proc::Async`.
- `Supply.from-list(a => 1)` ignores the named argument, as rakudo does.
- A call that no `multi` candidate takes says "none of these signatures
  matches:", the wording of the rakudo mutsu follows.
