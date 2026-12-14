# Grapheme and byte positions of a non-ASCII string convert in O(1)

A `Str` that is not plain ASCII keeps a cached grapheme index, so that
`.substr`, `nqp::ordat`, `nqp::findcclass` and the other positional
operations can turn a grapheme position into a byte offset. The index
stored the byte offset of every 32nd grapheme only, and each conversion
re-segmented up to 31 graphemes from the nearest stored one: about 2,000
instructions per position. A scanner that walks a non-ASCII string by
index paid that on every character. In Test::META's
`t/020-internals.t` this re-segmentation was 7% of the whole run.

The index now stores the offset of every grapheme, four bytes each (the
same width as Rakudo's grapheme array, and still nothing for an ASCII
string). A grapheme-to-byte conversion is one array read, and a
byte-to-grapheme conversion is a binary search.
