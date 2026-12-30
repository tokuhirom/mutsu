# A module's private `multi` stays out of an imported family

- `use A; use B;`, where `A` exports a `multi f` and `B` declares a `multi f`
  without `is export`, no longer adds `B`'s candidates to the `f` the program
  imported. A call was "Ambiguous", or answered by `B`; it depended on the order
  of the two `use` statements.
