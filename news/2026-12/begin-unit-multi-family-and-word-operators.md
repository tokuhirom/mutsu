# A BEGIN calls the unit's multi families and word operators at parse time

A `BEGIN` that calls a `multi` of the program's top level now runs when the parser reaches it, as
on rakudo (#20166, ADR-20414). So does a nested `BEGIN` whose call joins a scope's candidates with
the top level's. The loader installs the candidates and the `proto` declared ahead of the `BEGIN`
for its run only. A candidate declared after it is not there yet, as on rakudo, and the unit
registers its own candidates when it runs.

```raku
my ($early, $both);
multi sub a(Int) { 1 }
BEGIN $early = (try a('s'.Str)) // 'no';
multi sub a(Str) { 2 }
BEGIN $both = a(1) ~ a('s'.Str);
say $early, ' ', $both;   # no 12
```

A parse-time `BEGIN` that used a word operator the unit declares (`sub infix:<plus>`, then
`BEGIN $op = 1 plus 2`) died with "Two terms in a row". Its closedness scan did not see the
operator's routine as a callee, so the routine was never installed for the run. The scan now
names it, and the loader installs it like any routine the `BEGIN` calls.

Taking a scope's routines out after a run now also restores the `proto sub` markers. Before, a
`proto` installed for a run stayed marked, and the unit's own declaration of that top-level
`proto` then raised `X::Redeclaration`.

In `t/control/begin-prologue-inner-calls.t`, 28 nested BEGINs are now kept, down from 32.
