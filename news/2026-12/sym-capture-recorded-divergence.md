# `<sym>` keeps capturing `$<sym>`, recorded as a divergence

In a `:sym<...>` candidate, rakudo 2026.11's RakuAST frontend makes `<sym>` an
uncaptured literal, so `$<sym>` is `Nil` everywhere. That breaks raku-doc's own
`<sym>` example, which prints `Raku` by reading `.<sym>` in an action. mutsu keeps
the documented behaviour, which the legacy frontend also had. The difference is now
entry B8 of `docs/rakudo-divergences.md`, and a test pins the documented example.
