# A class with body lexicals composes at parse time

A class whose body declared a plain `my` variable (`class Counter { my $count
= 10; method count { $count } }`) did not compose when the parser closed it:
its body was not purely declarative. A `BEGIN` that named the class could then
not run at parse time, and every later `BEGIN` of the unit stayed in the
BEGIN-time prologue behind it (ADR-20786).

Such a class now composes at parse time with each body variable reduced to its
static half, so a parse-time `BEGIN` sees the variable's static value (`Any`,
as on rakudo). When the unit reaches the declaration it adopts the composed
class and runs the body's run-time part, the initializers, through the same
re-entry a block's class uses (#18070; ADR-19959 §2.2).
`t/modules/begin-prologue-package-body.t` now keeps no `BEGIN` in the
prologue (#20166).
