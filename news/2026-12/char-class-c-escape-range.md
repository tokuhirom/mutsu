# `\c[...]` can start a character class range

`<[\c[0x5D]..\c[0x10FFFF]]>` never matched: the class parser read a
`\c[...]` escape as a list of characters and pushed them one by one, so the
`..` after it was never seen as a range (#21730). `\x5D..\x10FFFF` worked.

A `\c[...]` that names a single codepoint is now one character, which can
start a range like any other. Decimal codepoints (`\c[93]`) are read too.
RDF::Turtle's `character` token is written this way, so its grammar could
not parse any IRI or string.
