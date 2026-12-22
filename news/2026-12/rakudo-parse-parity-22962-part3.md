# 23 more constructs rakudo parses (#22962, part 3)

More of the constructs kfly8 listed in #22962 (Rakudo 2026.11 parses them,
`mutsu-syntax` rejected them) now parse:

- A `:ver<>`/`:auth<>` adverb on the name of a `subset`, an `enum` and an
  `anon class` (the adverb is read and not yet kept), and `module ::N { }`.
- Trait arguments: comments inside `is export(...)` and `is native(...)`,
  `is rw()`, `is DEPRECATED( "x" )` and `is DEPRECATED("g", "1", "2")`, and
  `is required(...)` with any quoting or a constant string expression.
- A block as the left operand of a symbolic infix (`{ $_ } == 1`,
  `{ $_ } => 1`, `{ $_ } ~~ Int`).
- `$::x` and `&::f`, which name `$x` and `&f`.
- A user-declared symbol infix under `=`, `R` and `Z` in an expression
  (`say $x ♥= 2`, `$x R♥= 2`, `$x Z♥= 2`).
- `eager { ... }`, which now runs its block as rakudo does, and
  `whenever 1, 2 { }`.
