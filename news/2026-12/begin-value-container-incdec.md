# Stepping a BEGIN's static container answers 0 when undefined

`(BEGIN { $x })++` steps the static container the BEGIN hands out, and its
old value is now `0` when the container is undefined, as for a variable
operand: `sub inc { my $x = 0; (BEGIN { $x })++ }` answers `0`, then `1`,
as on rakudo. The generic `++`/`--` path for an operand that is not a named
variable used to hand back the undefined `Any` itself (#20856).
