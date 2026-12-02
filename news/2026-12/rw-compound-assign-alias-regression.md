# Compound-assignment operator aliases write their variable again

The German 0.0.3, Chinese 0.0.3 and Spanish 0.0.2 localization distributions declare
compound-assignment aliases such as `my &infix:<minus_gleich> = sub ($a is rw, $b) { $a -= $b }`.
The 2026-12-02 ecosystem ledger (mutsu `d5ab8b6d`) measured their operator tests at 27/30: after
the first alias call on `$x`, a re-assignment `$x = 20` followed by a second alias call left `$x`
at 20.

The cause was ADR-19693 stage 3a (#19823). The first `is rw` bind promotes the caller's slot to a
shared cell. The second call carried the variable as the value inside that cell, not as the cell
itself, so the binder's "the slot holds the very binding the argument carries" check failed. The
call fell back to the by-name route over a slot that already held the cell, and the write never
reached the caller. Stage 3b (#19836, `caller_slot_promote`) accepts a slot holding a cell when the
argument carries the value in it, which fixed it on `main` before this issue was worked.
Reverting that one condition reproduces the failure exactly.

The operator-alias shape had no test of its own, so
`t/lang/operators/user-infix-rw-compound-assign-alias.t` now pins it. It covers re-assignment
between alias calls, the named-call form, a routine body, and an alias closure handed out by another
routine the way the distributions' `sub EXPORT` does it. All three distributions are green again
next to rakudo (#19868).
