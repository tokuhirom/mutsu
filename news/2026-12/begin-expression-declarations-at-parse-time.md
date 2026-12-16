# A blockless BEGIN that declares a variable in its expression runs at parse time

A blockless `BEGIN` whose statement declares a plain `my` variable inside an
expression, such as `BEGIN %*ENV<X> = (my $f = -> { 42 })()` or
`BEGIN say (my $x = 5)`, now runs when the parser reaches it, as rakudo runs
it. The variable is declared in the unit holding what the `BEGIN` left, the
way `BEGIN my $x = EXPR` already was. Before, such a `BEGIN` waited for the
unit's BEGIN-time prologue, so a slang `use` after it loaded first and a
later syntax error stopped the program before it ran (#20166).
