# Regex declaration attribute checks no longer enter the runtime parser

`token`, `rule`, and `regex` declarations now find illegal attribute
interpolations with a source scan below the parser. It shares attribute-symbol
recognition, code-block rules, and the `X::Attribute::Regex` message with regex
literal validation. Quoted atoms, enumerated character classes, comments, and
larger code expressions remain exempt. This removes the
`src/parser/stmt/class/grammar_module.rs` dependency on `runtime::regex_parse`
from the layer-dependency ratchet (#20250).

The remaining regex upward edge is
`src/parser/primary/regex/adverbs.rs::validate_regex_pattern_or_perror`, which
still calls `runtime::regex_parse::validate_regex_structurally`. Its next step
is to separate the structural parser and its diagnostics from the runtime
matching context, so literal validation can call the lower layer directly.
