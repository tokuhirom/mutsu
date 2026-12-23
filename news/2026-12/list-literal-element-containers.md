# A list literal's elements are the variables' own containers

An element of `($u, 2)` that is a variable keeps that variable's container, and
the value beside it has none, as in Rakudo (#23107).

- `for $u, 2 { $_ = 9 }` and `($u, 2).map({ $_ = 9 })` write `$u`, then refuse
  the `2`. The whole list used to count as immutable.
- `for $u, 2 -> $x is rw { ... }` binds `$u` and raises `X::Parameter::RW` for
  the `2`. The assignment to it used to be lost.
- `($u, 1)[0].VAR.name` is `$u`, and a warning about such an element names the
  variable. `.VAR.default` works on it.
- An `is copy` parameter of a `for`, `.map`, `.grep`, `.first` or `.sort` block
  no longer writes the caller's variable or array element.
