# More compile-time reports that match rakudo

- A `method`, `submethod`, `token`, `rule` or `regex` outside of a class
  (`method foo { }` in the mainline or in a module) gets the worry "Useless
  declaration of a has-scoped method", with the advice to write `my method foo`.
- A call that can never bind to a parameter typed by a `subset` is refused at
  compile time, and the report spells the subset out:
  `Int $n where { ... }`.
- An error at the end of a file that ends with a newline shows the place as
  `------> <BOL><HERE><EOL>`, and an error in a radix number (`:16<zz>`) points
  at the number instead of the start of the line.
- A `when` with a regex that does not match has the value `Nil`; with a literal
  it is `False` for an undefined topic as well.
- `s///` and `S///` on a topic that was never set warn about an uninitialized
  value.
- `no fatal` works in a `try` block: `try { no fatal; +"a" }` answers the
  Failure. The pragma had no effect there.
- A method argument that a `subset` rejects (`method f(UInt $n)` with `-2`) is a
  failed *constraint* type check, as for a sub. Calls with a coercion parameter
  or a capture sub-signature are left to the binder, whose message names the
  routine where rakudo's does.
- The worry "Redeclaration of symbol" points behind the traits and the shape of
  the second declaration, and is given for `my $x .= new` too.
