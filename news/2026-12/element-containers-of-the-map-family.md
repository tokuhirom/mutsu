# `.map`, `.deepmap`, `.duckmap` and `.nodemap` hand out containers

- The block of `.deepmap`, `.duckmap` and `.nodemap` gets the element's
  container. `@a.duckmap({ $_++ })` and `@a.nodemap({ $_++ })` write `@a`, a list
  of `$_` that the block returns shares the element, and a typed array checks
  what is stored.
- A `.map` block that ends in a variable around it answers the variable:
  `$_++ for (1, 2).map({ $k })` counts `$k` up instead of dying.
- `(1..Inf).map({ $k = $_ }).head(3)` is `(1 2 3)`, where it was `(3 3 3)`.
