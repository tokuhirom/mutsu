use Test;

# A `\c[...]` codepoint escape inside a character class can be a range
# endpoint, on either side (RDF::Turtle's `character` token).

plan 7;

ok  "a" ~~ /^ <[\c[0x20]..\c[0x7A]]> $/, 'radix \c[...] on both ends of a range';
ok  "a" ~~ /^ <[\c[0x5D]..\c[0x10FFFF]]> $/, 'range up to the last codepoint';
nok "[" ~~ /^ <[\c[0x5D]..\c[0x10FFFF]]> $/, 'a codepoint below the range is rejected';
ok  "a" ~~ /^ <[\c[93]..\c[0x10FFFF]]> $/, 'decimal \c[...] range start';
ok  "B" ~~ /^ <[\c[LATIN CAPITAL LETTER A]..\c[LATIN CAPITAL LETTER C]]> $/, 'named \c[...] range';
ok  "Z" ~~ /^ <[\c[0x5A]]> $/, 'a lone \c[...] still matches its codepoint';
ok  "a" ~~ /^ [ <[\c[0x20]..\c[0x5B]]> || <[\c[0x5D]..\c[0x10FFFF]]> ] $/, 'alternation of two ranges';
