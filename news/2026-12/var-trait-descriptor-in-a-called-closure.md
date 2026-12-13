# A variable trait's custom descriptor reaches a `my` in a closure called later

A variable trait that binds a custom Scalar descriptor (ADR-20492), such as
Trait::Traced's `is traced`, only hooked a `my` declared in a bare block run
in place. In a closure passed along and called later (`run { my $b is h = 2 }`)
or stored and called (`my &c = { my $c is h = 3 }; c()`), the declaration's
container got no descriptor, so `assigned` never ran.

Each entry's container takes the descriptor from the static cell the BEGIN
prologue lifted for the declaration. Creating the closure gave that cell's
binding one more level of indirection (a binding cell, #9207, because the
lifted trait body rebinds it to the container the parse-time trait hooked),
and the copy read the binding cell instead of the container behind it. It now
follows the chain to the container that holds the descriptor.

Trait::Traced's `t/04-variables.t` scalar cases 2-7 now pass (15 of 32, up
from 11), because its `trace` helper runs every traced declaration in a block
it calls (#21532). The `@`, `%`, `&` and `our` cases are still open
(#20492).
