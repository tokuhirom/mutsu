# A proto-token `<sym>` earns its literal's LTM credit

In a `:sym<...>` candidate, an unquantified `<sym>` now ranks like the literal it
stands for when longest-token matching breaks an equal-length tie. rakudo 2026.11
does the same: `token v:sym<ab> { <sym> }` beats an earlier-declared
`token v:sym<cc> { <-[/]>+ }` on the input `ab`, because a literal prefix outranks
a character class. Before, mutsu treated `<sym>` like a written capture group,
which ends the literal prefix, so the first-declared candidate kept the tie.

A written `$<sym>=[...]` alias, `<alias=.sym>` and a quantified `<sym>+` still earn
no credit, as on rakudo. `<sym>` keeps exposing `$<sym>` (divergence B8).

Three local tests that pinned the old ranking now expect rakudo's output, with
the maintainer's approval (#20876).
