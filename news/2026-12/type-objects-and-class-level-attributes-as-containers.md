# A type object binds as itself, and `my $.x` in a class is a container

- `{ $_ = 5 }(Int)` and `@a.map({ $_ = 3 })` over a type object die as they do
  in rakudo: a block binds `$_` to the argument, and a type object, an array or
  the element of a list has no container behind it. Before, the write was lost
  without an error (#24179).
- `my \c := callsame` and `my \c := ($x = 5)` bind the container that the call
  or the assignment hands over, so a later write to `c` reaches it. `callsame`
  also works in a multi that is assigned to: `f(3) = 4`.
- A scalar attribute at class level (`my $.x`, `our $.x`) checks its type,
  takes `is default(…)`, and is handed out as a container by its accessor.
- `my Cool ($c, $d) = Int, Str` assigns the type objects; before, both held
  `Cool` (#24198).
- The read-only `$x` of `for @a -> $x`, `.map(-> $x …)`, `.grep` and `.first`
  keeps the value the item had when the iteration began. Before, it followed a
  later write to an element that was bound to a variable.
