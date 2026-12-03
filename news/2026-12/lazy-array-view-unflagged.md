# A lazy-tailed Array answers questions about itself; its view is a plain list

ADR-19760 S3a (the §6 amendment, Option C). A method call on an `Array` with a
lazy tail reads the array's elements through a lazy view. That view used to be
an array-context `LazyList`, so it could stand in for the array when a method
asked what the receiver *is*. It is now a plain lazy pipe, and the lazy step
runs with the array itself as its receiver:

- `gist`, `Str`, `raku` render `[...]` / `...` because the receiver is an
  `Array`, not because the list carries a flag;
- `default` and `of` read the array's own `ArrayData` descriptor;
- an `X::Cannot::Lazy` refusal (`.sum`, `.pick`) names the receiver's type;
- `.^name` and the other metamethods, and `sink` (a no-op on any `Array`),
  never reach the view.

Behaviour is unchanged; what changed is where each answer comes from. The
view was the last producer of array-context lists for a tailed Array, so S3b
and S3c can now retire the flag and the readers that branch on it.
