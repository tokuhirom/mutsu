# A character class can subtract a named rule before a bracketed set

A composed character class whose named-rule subtraction is followed by a
bracketed set, such as `<+[\N] -[\h] -delimiter -[\\]>`, ends in `]`. It was
therefore parsed as a purely bracketed composition, which dropped the named
part and every part after it. A composition with any named or property part
now goes to the combined-class parser. TXN::Parser's `<basic>` include lines
parse as on rakudo (#20628).
