# A subset with a bare-block `where` is made at parse time

A subset whose `where` is a bare block now composes at parse time, as one
with a WhateverCode `where` already did (ADR-20414, #20166), when the block
reaches nothing of the unit but its own topic: `subset P of Int where
{ $_ > 0 }`, `where { .is-prime }`. The closed analysis
(`compose_at_parse::is_closed`) counts `$_` inside a bare block as that
block's parameter. A later BEGIN then checks against the subset at parse
time instead of staying in the prologue. A block that reaches a variable of
the unit still keeps the run-time registration.
