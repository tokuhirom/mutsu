# `$x.VAR.WHICH` no longer changes after an `EVAL` closure over `$x`

```raku
sub f {
    my $q = 1;
    my $w = $q.VAR.WHICH;
    EVAL q[my &n = { $q }];
    say $q.VAR.WHICH eqv $w;   # True, as in rakudo (was False)
}
```

An `EVAL`'d closure over a caller lexical boxes it into a shared cell at run
time, when the closure is created. A `.VAR` taken before that minted its id
from the process-wide counter, and every `.VAR` after it derived the id from
the new cell's address (ADR-0057), so the same container changed identity.

The cell now adopts the id of the reflection its name already had. The next
`.VAR` finds that cached reflection still describes the name's container, so
it hands it back, and a `.VAR` in the `EVAL`'d closure derives the same id
from the shared cell. The adopted id lives in the cell's optional side box,
so a cell that never adopts one stays the same size. A cell whose own address
was already shown as an identity never adopts another, a name rebound with
`:=` keeps moving to the other container (ADR-21433 D2), and no two cells
take the same id.

This covers every run-time boxing path at once (`EVAL` captures, escaping
reflective captures, method-inherited scalars), because the adoption happens
at the `.VAR` call, not at the boxing site. Closes #22042.
