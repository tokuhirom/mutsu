# More core methods given a list, a pair or a block follow Rakudo

- `.tree((1, 2))` takes the number of elements of the list as the level.
- `Instant.from-posix(5+0i)` is refused, and so is `Str.encode(5)`.
- `Int.skip((a => 1))` and `Int.sort((a => 1))` have no matching candidate.
- `"5".round({ 1 })` fails with `X::Coerce::Impossible`.
- `5.subst-mutate("5", "6")` throws `X::Parameter::RW`, and a variable that holds
  a list, a range or a `Match` can be the receiver.
- `Hash ~~ (a => 1)` is `False`: the type object has no such element.
- `.reduce` of a `Match` or a `Capture` has one item, the object itself, while
  `.collate` and `.sum` read the captures.
- `BIND-KEY` and `BIND-POS` on a value without elements throw `X::Bind`, and the
  subscript protocol methods of a type object answer `Any` and `False`.
