# A BEGIN closure called earlier in the same statement is seen by the read

A scalar that takes its static value at its first touch (ADR-21236) now takes
it at the read itself when the statement only reads it, not before the whole
statement. So a `BEGIN`-time closure the statement calls first is seen:
`my $w; BEGIN { $c = { $w = 5 } }; say $c() + ($w // 0)` prints `10`, as in
rakudo, instead of `5`. A statement that also writes, binds or passes the
variable still refreshes it before the statement.
