# A `my class` body's own `my` no longer overwrites a same-named outer variable

Take a `my class` declared in a routine whose body declares a `my` with the
same name as a file-scope variable the routine reads, such as
`my $y = 7; sub q($x) { my class H { my $y = $x; method m { $y } }; H.m ~ "/" ~ $y }`.
Before this fix, running the body stored its `$y` into the file-scope `$y`.
That overwrote the outer variable for the rest of the program, and the
class's methods read Nil. When the body's frame finished, its own `my` was
treated as the compunit's variable of that name. Now it is the body's own
binding, as a routine's own declaration already was (#19887). `q(1)` gives
`1/7`, as in rakudo. Fixes #22043.
