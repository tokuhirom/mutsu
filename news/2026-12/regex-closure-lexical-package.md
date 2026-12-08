Regex code in a stored literal now compiles and runs in the package where the
literal was defined. A match from another package no longer changes
`$?PACKAGE` inside `<{ ... }>`; the literal also keeps its defining
distribution for that code's compilation. Ordinary and adverb-bearing regex
values share the behavior. This advances ADR-0050 Slice 3 (#11675).
