# Four more constructs rakudo parses

The last four rows of the #22772 table now parse and run as on rakudo (#22807):

- A `with` / `orwith` / `else` pointy block with several parameters
  (`orwith 1 -> $v, $w? { }`) is called with the tested value, so its
  signature binds it: `$w?` stays unbound, and a required `$w` dies with
  "Too few positionals".
- `.=succ && 1`, `.=succ || 1` and `.=succ // 1` at the start of a statement
  parse as one expression, like `.=succ andthen 1` already did.
