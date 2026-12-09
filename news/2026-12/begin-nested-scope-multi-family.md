# A nested BEGIN calls its scope's multi family at parse time

A `BEGIN` nested in a routine or a block that calls a `multi` declared in its scope now runs when
the parser reaches it, as on rakudo (#20166, ADR-20414). The loader installs the whole family the
call dispatches over for the `BEGIN`'s run only, and takes it out again afterwards, as it already
did for a scope's plain `sub`. The family is the scope's candidates and `proto`, joined by those of
the scopes around it up to one with a `proto`.

```raku
my $x;
sub f { multi sub h(Int) { 'i' }; { multi sub h(Str) { 's' }; BEGIN $x = h(1) ~ h('a') } }
say $x;   # is
```

A nested routine `proto` that is not `our` no longer holds every later `BEGIN` of the unit in
the BEGIN-time prologue. It now only keeps a later `use` from overtaking it, as a nested `multi`
candidate already did.

A family that would also take candidates from the unit's top level, an import or the setting
still keeps its `BEGIN` in the prologue. In `t/control/begin-prologue-inner-calls.t`, 32 nested
BEGINs are now kept, down from 36.
