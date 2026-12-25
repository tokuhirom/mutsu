# A stray closing bracket in a regex says what was not closed

`/a)/` stops at the `)` with "Unable to parse regex; couldn't find final '/'",
as in Rakudo. It named the start of the regex and called the bracket an
unrecognized metacharacter before. `m/a)/` and `s/a)/b/` name the terminator,
`/[a)]/` the group that is still open, and `token t { a) }` is a "Malformed
token" (#24291).

The pattern of `S/a-/b/` is now checked when the program is compiled, like
that of `s///`. A mistake in it went unnoticed before.
