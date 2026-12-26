# `@a[0;1] = Nil` resets the element, and no longer writes into a List

- A `Nil` stored through `@a[0;1]`, `%h{'a';'b'}`, a slice of them or
  `.ASSIGN-POS(0, 1, Nil)` leaves the element's default: `Any`, the element
  type or the `is default` value. It used to leave `Nil` (#24336).
- `@a[0;1] = 5` where `@a[0]` is a List, a Range, a Seq or a Map dies, as in
  Rakudo. It used to change the List or the Map.
- `@a[0][1] = 5` over a Range, and `@a[0]<k> = 5` over a Map, die too.
