# A `}` at the end of a line ends the statement before a comparison operator

A block-final closing brace followed by a newline ends the statement in
Raku, so the next line starts a new statement. mutsu applied that rule at
most precedence levels, but not at the comparison level, which also detects
misused metaoperators such as `!.`. A line starting with `!.defined` after
`my $f = sub { ... }` was therefore read as a negated `.` metaoperator and
rejected with "Cannot negate . because it is too fiddly".

An anonymous `regex`/`token`/`rule { ... }` declarator had the same problem
at every level: it is parsed as a literal, and literals were assumed to be
quotes (`q{...}`), whose closing brace does not end a statement. A regex
declarator is now told apart from a quote by its declared source.

Email::Address, from the REA-only ecosystem sweep (#20342), now loads.
