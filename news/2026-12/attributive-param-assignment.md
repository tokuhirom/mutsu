# An attributive parameter is an assignment to its attribute

- `submethod BUILD(:%!h)`, `method m(@!a)` and `:$!x` check the argument
  against the attribute's type, as an assignment does. `has Int $.x` no longer
  takes a string through `BUILD(:$!x)` (#23327).
- A Pair or a Bag given for `:%!h` becomes a Hash, and a `Nil` element becomes
  the attribute's default or the type object of its element type (#23327).
- An omitted `:$!x` stores `Any`, so `has Int $.x; submethod BUILD(:$!x) { }`
  without an `x` is refused, as in Rakudo. Write `Int :$!x` to accept it (#23327).
