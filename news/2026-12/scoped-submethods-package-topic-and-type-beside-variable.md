# `my submethod` is a routine, a package body shares `$_`, and `::<$Dir>` beside a type `Dir`

- `my submethod p` and `our submethod p` in a class or role are routines:
  `self.&p`, `p(self)` and `C::p($obj)` call them, and a method call no longer
  finds a `my` one. `my multi submethod` parses.
- An assignment to `$_`, or a match that sets `$/`, in the body of a class or
  module reaches the code around it also when nothing had set them before.
- With `my $Dir` beside a type `Dir`, `::<$Dir>` answers the variable and
  `::<Dir>` the type; a capitalized variable is listed as `$Dir` (#25252).
