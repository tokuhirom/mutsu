# A routine a BEGIN calls stores into the unit's hash

`my %t; sub f { %t<k> = 2 }; BEGIN f(); say %t` now says `{k => 2}`, as on
rakudo (#20485). A parse-time `BEGIN` bound the unit's arrays and hashes by
value, so a routine it called, or declared, captured a second reference to the
hash node, and the routine's element store copied the node on write and kept
the copy to itself. The run now binds each array and hash in a shared cell, as
a run-time closure captures one (ADR-0024), so every routine stores into the
pad's own node, which the unit adopts; the cell comes off again after the run.
