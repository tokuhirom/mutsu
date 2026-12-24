# Mistakes in a regex are compile-time errors, in declarations too (#23497)

The body of a `token`, `rule` or `regex` declaration was not checked the way a
`/.../` literal is, so `token t { a+ + }` compiled and failed at run time or
never. It is checked now, and both report what they used to accept:

- an empty count (`a ** 9..8`), `**` without a count, `a * * 3`, a quantified
  `$` or word boundary (`a$*`, `<<+`), and `%` after an unquantified atom;
- a `:` with no atom to control (`a* : b`);
- a variable that is not declared (`/@no/`, `/{ $no }/`);
- `<sym>` outside a `:sym<...>` candidate of a proto.

`a? % ","`, `/^:/` and `/a$. b/` are accepted, as in Rakudo.
