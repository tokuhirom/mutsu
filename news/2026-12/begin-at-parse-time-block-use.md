# A parse-time BEGIN may `use` a module in its own body

A top-level `BEGIN` of the program whose body `use`d a module and called what
it imported (`BEGIN { use Test; plan 1; ok 1 }`) waited for the BEGIN-time
prologue, and so did every compile-time effect after it (#20166).

It now runs at parse time when the module is one the parse already loaded, or
`Test`. The names the body's `use` imports count as the body's own lexicals,
like the subs it declares. A `use lib` in the body still keeps the `BEGIN` in
the prologue, since it changes the search path for the whole process.
