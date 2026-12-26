# A no-break space is part of a word in every word quote

`qw`, `qqw`, `qww`, `«…»` and the subscripts inside a string split their text at
a no-break space (U+00A0, U+2007, U+202F). Only `<…>` kept it, as Rakudo does
for all of them (#24491).

`%h\«a»` and `%h\<<a>>`, a subscript after an unspace, were syntax errors.
