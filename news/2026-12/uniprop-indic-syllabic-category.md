# `uniprop('Indic_Syllabic_Category')` answers the real category

`.uniprop('Indic_Syllabic_Category')` (alias `InSC`) returned `Other` for
every codepoint. It now reads a run table generated from rakudo by
`scripts/gen-insc-table.raku`, so U+11052 is `Brahmi_Joining_Number`,
U+0915 `Consonant`, and so on. Exposed by the roast refresh that dropped the
rakudo TODO on `S15-unicode-information/uniprop.t`.
