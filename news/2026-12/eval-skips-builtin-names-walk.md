# An EVAL no longer reads the built-in dynamic names to find the caller's lexicals

Each string `EVAL` walks the caller's environment several times to collect the names it can
see (its lexical variables and `&` routines). Every walk also read the environment's shared
base tier, about 140 built-in names such as `$*OUT` and the enum constants, and then threw
them all away. The base tier now keeps, once, the short list of its names that a user could
have declared, and those walks read only that list. The `Iterator` and
`CompUnit::Repository` role preludes also check for their trigger word before they look any
further.

The arithmetic `EVAL` of #22586 went from 437k to 391k instructions per call (ADR-22586 D5).
