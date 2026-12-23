# Reading an array that the code run in between assigns

- `.map`, `.grep`, `.first`, `.deepmap`, `.duckmap`, `.nodemap`, a `gather`
  over a `for` and a `for` over a shaped array go on with the elements the
  array held when their block assigns it wholesale. `.deepmap` and `.duckmap`
  used to read freed memory there.
- The topic of a `for` over a native array is a reference to the slot, so an
  assignment to the array is seen through it.
- `\(@h)[0] = 7, 8` assigns `@h`, `$c[0][1] = v` stores into the captured
  array, and `\($v)` captures the variable's container whatever it holds. A
  store into a missing element or a value, and a bind, die; they were lost or
  replaced the Capture (#23222).
- `\($obj) ~~ :((:$name))` destructures the value the captured variable holds,
  and a `Pair` through its `key` and `value`.
