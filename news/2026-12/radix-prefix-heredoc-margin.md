# Radix prefixes, code in heredocs, and three diagnostics

- `:16<0xFF>`, `:8<0o17>`, `:10<0d12>` and `:2<0b11>` (and the call forms such
  as `:16("0xFF")`) read the number that the prefix says. They were refused as
  malformed.
- Code that goes over several lines inside an interpolating heredoc
  (`{...}`, `$(...)`) no longer counts for the margin. A string inside the
  code keeps its spaces, and there is no "Asked to remove 2 spaces" warning
  for the code's own lines.
- `/<?"b">/`, `/<!"b">/` and `/<"b">/` say which characters could not be read
  instead of failing with an internal error. A regex with several errors
  prints each of them; it printed `X::Comp::Group`.
- A space inside `<?before a b>` gets the "Space is not significant here"
  warning.
- A curried expression whose value nobody uses, such as the right side of
  `.grep: * > 1 and * < 5`, gets the "Useless use" warning.
- `do given 5 { when 3 { } when 4 { } }` on one line says "Strange text after
  block" at the block, as the statement without `do` does. Any error inside a
  control statement read as a term is now reported where it is.
