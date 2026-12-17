# `for %h.values -> $v` no longer makes every hash element a container

A `for %h.values -> $v { ... }` loop turned every value of `%h` into a shared element container
before the first iteration, and dropped those containers again afterwards. The readonly `$v` never
needs one: rakudo binds a readonly parameter to the value. The topic form (`for %h.values { ... }`)
already skipped the containers when the body could not tell the difference (#14495). A plain
readonly `$v` now does the same when the body passes the same allow-list and never names `%h`. A
body that names `%h` could store into it while the loop runs, and that store must reach the values
still to come.

The values sweep of Raku++'s `hashfill` kernel went from about 3.8k to 0.46k instructions per
value (callgrind, release build, 20,000 keys). The whole kernel now runs in about 70 ms on a 4-core
container, where rakupp 5.12 took 80 to 150 ms.
