# A BEGIN's dispatchee keeps its source position among a family's candidates

A dispatchee that a parse-time `BEGIN` adds to a scope's `proto` with
`add_dispatchee` used to land after every candidate the scope declares. Now it
ranks where the `BEGIN` sits in the source, as on rakudo (#20934):

```raku
proto q(|) {*}
multi q(Int $x) { 'i' }
BEGIN &q.add_dispatchee(sub (Str $) { 's' });
multi q(Num $) { 'n' }
say &q.candidates.map(*.signature.raku);   # (:(Int $x) :(Str $) :(Num $))
```

The site prototype (ADR-20879 R1) records, for each dispatchee, its anchor (the
scope's `multi` candidate the `BEGIN` follows) and the declaration stamp it
took at parse time. A family the parse stamps (the program's top level,
ADR-17558 5b) ranks the dispatchee by that stamp. In a nested scope, whose
candidates the run stamps, the dispatchee takes the next stamp when its anchor
registers. That puts it right after the anchor and ahead of the scope's later
candidates. `.candidates` and an equal-narrowness tie both follow from it.
