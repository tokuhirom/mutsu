# An endless list stored through another holder of an array makes it lazy

- After `sub l() is rw { @a }; l() = 1..Inf`, or `f(@a)` with
  `sub f(@p) { @p = 1..Inf }`, `@a` reads the elements as they are needed and
  `@a.is-lazy` is True. The array used to stay empty or the store died (#23822).
- `l() = gather { … }` and `l() = (1..5).map(…)` store the elements; the array
  or hash used to end up empty.
