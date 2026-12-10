# A BEGIN in `is default(...)` no longer holds later BEGINs back

`my $x is default(BEGIN { @log.push(1); 5 })` runs its `BEGIN` at parse
time. Because the body reached a unit variable (`@log`), the trait argument
the parser kept was the run's replay: the bindings of that variable, then the
value `5`. The prologue-effect check only accepted a literal default, so it
counted the declaration as a BEGIN-time effect. Under ADR-20786 that kept
every later `BEGIN` of the unit in the prologue, and a later
`BEGIN $seen = $x` read `Any` instead of `5`.

The declaration now counts as a scalar with the replay's literal value as its
default: its pad container holds that default from the start, as it does for
`is default(5)` (#20166). This is also the first kept BEGIN of
`t/control/begin-prologue-nested-positions.t`, which goes from 10 kept BEGINs
to 7.
