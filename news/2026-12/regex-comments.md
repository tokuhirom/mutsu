# Comments, `:s` groups and word boundaries in a regex

``rule { a #`(x) b }`` never matched, and a comment in front of a quantifier or
a separator (``/a #`(x) +/``, or a `# …` line before the line of the `+`) was
refused with "Quantifier quantifies nothing". A comment now counts as a blank in
both places: significant in a `rule` and under `:s`, and looked past before a
quantifier.

Three related places now follow rakudo as well: the blank that ends a group
with its own `:s` in a token (`token { [ :s a b ] c }`), a `:s` at the start of
a group with several alternatives, which held in the first one only, and blanks
next to `<<` and `>>` in a `rule`.
