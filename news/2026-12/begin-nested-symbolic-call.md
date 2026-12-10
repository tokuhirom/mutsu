# A nested BEGIN calls a routine through a literal symbolic lookup at parse time

A `BEGIN` nested in a routine that calls a routine through a symbolic lookup of a literal name
(`&::('helper').()`) now runs when the parser reaches it, like one calling `helper()` (#20166,
ADR-20414 A2). The lookup finds the same routine the plain call names, so the loader reads it as
that call and installs the routine for the run. The routine can be a `sub` or a `multi` family of
a scope around the `BEGIN`, a routine of the unit, or a core routine. A lookup of a computed name,
or of a qualified one, still keeps the `BEGIN` in the BEGIN-time prologue.

```raku
my $r;
sub f { sub helper { 'sym' }; BEGIN $r = &::('helper').() }
say $r;   # sym
```

A nested `BEGIN` whose regex called a `token`, `rule` or `regex` of a scope around it as a
subrule (`my token t { x+ }; BEGIN $ok = so 'axxb' ~~ /<t>/`) was run at parse time without the
token, and died with "No such method 't' for invocant of type 'Match'". The parser now records
the tokens each scope declares, and the loader keeps such a `BEGIN` in the prologue until it can
install them.

In `t/control/begin-prologue-inner-calls.t` the count only changes once the `with-eval-var`
`BEGIN` ahead of these stops being kept (#20812).
