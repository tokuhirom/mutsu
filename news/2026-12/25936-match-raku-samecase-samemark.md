# `Match.raku` can be read back, and `samecase` knows the final sigma

`Match.raku` wrote `$`, `@`, `{` and control characters of its text as they
are, so `EVAL` of it failed or read another text. They are escaped as in
`Str.raku` now. `samecase` converts a run of one case as one string
(`"ΟΔΟΣ".samecase("Aa")` is `Οδος`), and `samemark` puts all that follows a
character's first codepoint on the target's first codepoint, as Rakudo does
for Hangul and emoji (#25936).
