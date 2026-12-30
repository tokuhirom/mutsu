# A declaration behind `try` belongs to the block around it

`{ try my $e = 4; say $e }` with an outer `$e` declared the inner variable in a scope of the `try` alone, so the statements behind it read the outer one. A prefix `try` or `do` opens no scope, and the variable is there (without a value) when its initializer dies.

Also:

- `my \b = ($v := $y)` and `my $c := ($v := $y)` bind the container `$v` is bound to, not its value.
- `e<a> = 9` on a sigilless parameter that a closure captured was refused when an inner block of the closure had a read-only `\e` of its own (#25663).
- A Junction given to a `my multi` of the running routine is threaded over that routine's own candidates, by name too (#25652).
