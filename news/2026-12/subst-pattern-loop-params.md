# A substitution pattern sees the loop parameters it names again

`for %map.kv -> $from, $to { $text ~~ s:g/$from/$to/ }` left `$text` unchanged. The
substitution's pattern is kept as source text and resolves `$from` by name when the
substitution runs, so the frame's locals must be mirrored into the name-keyed environment.
The check that decides this looked at regex constants and at the replacement, but not at a
substitution's own pattern. It had worked only because the replacement thunk used to sit in
the chunk's statement pool, which mirrored every local; #19771 narrowed that, and the
missing case showed.

An interpolating substitution pattern now counts like an interpolating replacement. This
fixes the ecosystem regressions in Text::Homoglyph::Cyrillic, Text::Homoglyph::ASCII and
App::Stouch (#19825, #19826, #19827).
