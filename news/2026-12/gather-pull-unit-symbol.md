# A gather pull no longer rewrites `?FILE` by string

Every pull from a `gather` makes the running code the compunit the gather was
written in, so a gather returned from a module still sees that module's
imports. That step used to go through the string form of the file:

- it re-interned the unit's path;
- it allocated `"?FILE"` and its `Str` value;
- it looked `?FILE` up by name.

It also wrote the env even when the pull came from the gather's own compunit,
which is every recursive pull in a module like Math::Sequences.

The step now uses the unit's `Symbol` and the well-known `?FILE` symbol. It
leaves `?FILE` alone when the running code is already in that compunit, or
when `?FILE` already names the file. A nested-gather loop (`sub g($n) { gather
loop (...) { take $i } }`, pulled 20,000 times) went from 389M to 347M
instructions (-11%) (#19680).
