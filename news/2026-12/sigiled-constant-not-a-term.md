# A `$` constant no longer hides a routine of the same name

`constant $x` declares the variable `$x`, not a term `x`. mutsu registered the
bare name as a term anyway (a scalar's compiler name carries no sigil), so a
call `x(...)` written before the routine's declaration became a call of the
constant's value:

```raku
constant $x = 5;
say x(3);             # rakudo and now mutsu: x3
sub x($a) { "x$a" }
```

The same happened to an importer. Time::Repeat exports
`constant $hhmm is export` and calls its own `my sub hhmm($h, $m)` from a sub
declared above it, and that call ran as a term call with no arguments. Neither
the local declaration nor the module export scan registers a `$` constant as a
term any more. Every Time::Repeat test file now matches rakudo (#20820).
