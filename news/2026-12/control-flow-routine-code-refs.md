# `&emit`, `&make`, `&callframe` and `&callsame` are code objects

The dynamic control-flow routines (`emit`, `callframe`, `make`, `callsame`, `callwith`,
`nextcallee` and `lastcall`) were callable but were `Nil` when taken as `&name`. Each
is now a setting row (ADR-20164) with rakudo's signature. The row is an anonymous
sub whose body calls the builtin, and the builtin acts on its caller's state: the
innermost supply (`emit`), the frame one level up (`callframe($level + 1)`), the
caller's `$/` (`make`), or the multi dispatch (`callsame` and kin). So
`my &e = &emit; supply { e(1) }` emits into that supply, and `&callsame()` inside a
candidate calls the next one.

`samewith`, `nextsame` and `nextwith` act on the calling routine itself, so they
are not rows. `&take`, `&take-rw`, `&succeed` and `&done` need rakudo's proto shape,
which waits on #20277, #20278 and #20279.
