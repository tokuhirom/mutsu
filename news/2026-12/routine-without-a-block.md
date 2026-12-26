# A routine without its block is "Missing block"

- `sub f($x)`, `method m`, `multi f($x)`, `my $x = sub ($a)` and the like say
  "Missing block" instead of "Confused" or "Two terms in a row". The error
  names the line the parser got to and shows the end of the header, as rakudo
  does; so do `if 1` and `class A` in front of a new line.
- `proto f($x);`, `proto f($x)` and `proto token t;` were accepted and are
  refused now.
- `sub f($x) --> Int { }`, with the return type outside of the signature, was
  accepted and is refused now.
- An error at the end of the file shows its place, `<BOL><HERE><EOL>`.
