# A routine's `my class` body runs as statements of the routine

A class declared in a routine with a simple per-entry body, such as
`sub f($x) { my class C { my $y = $x * 10; method m { $y } }; C.m }`, used to
run that body through the class-body machinery on every call: `run_class_body`
executed the statements as separate chunks, persisted `$y` into the package's
lexicals, and injected it back into every method call. That also made the
declaration non-static, so each entry took the slower re-entry path.

Under ADR-17639 D2 the compiler now declares the body's scalar `my`s as slots
of the routine before the class registers, and compiles the body's statements
right after the registration op. The methods read `$y` as an outer lexical
through the capture cell D1 introduced, and the registered body is purely
declarative, so a re-entry takes the static path. Write order follows rakudo:
the capture is written where the declaration runs, then the body runs.

Bodies with anything else (a typed or non-scalar `my`, `our`, a nested `sub`
or type, a phaser, a `token`, a `my` whose name the routine already binds)
keep the class-body path.

Callgrind, release build, 2000 calls of the shape above: 224.7M to 155.3M
instructions (-31%).
