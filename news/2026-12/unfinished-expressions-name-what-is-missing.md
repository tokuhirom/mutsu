# An unfinished expression names what is missing, in strings and brackets too

An expression that stops behind an infix, or runs into a second term, was
reported in a different way in each place that reads one. In a string it was
sometimes not reported at all:

- `"@(1 +)"` and `"%(1 file)"` printed their source text; `$(1 + 2 3)` and
  `"$(1 + 2 3)"` ran as two statements.
- `[1, 2 +]`, `"@a[0 +]"` and `"$x.foo(1 +)"` said that the closing bracket is
  missing, and `sub f($a = 1 +) { }` that the block is.

They now say "Missing required term after infix", "Two terms in a row" or
"Strange text after block", at the place rakudo shows. `$x ++` says that the
prefix `+` requires an argument, and an unterminated heredoc, a gobbled block
and a declaration with two types point where rakudo points (#25208).
