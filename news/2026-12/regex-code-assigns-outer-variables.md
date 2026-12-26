# The code of a regex can assign the variables around it

- `my &x; "ab" ~~ / a { &x = { 9 } } /` stores into `&x`. It was refused with
  "Cannot modify an immutable value", as if `&x` were a routine.
- The replacement of `s///` and `S///` reads what the pattern's code assigned:
  `my $x = "o"; s/ { $x = "z" } a /$x/` inserts `z`. It inserted the value from
  before the match.
- A variable that the pattern declares keeps what the replacement assigns to it:
  after `s/ :my $x = "z"; a /{ $x ~= "q"; $x }/`, `$x` is `zq`.
