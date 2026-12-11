The `\n` escape in double-quoted strings now uses the lexical newline
selected by `use newline`. String encoding and buffer decoding preserve
the newline codepoints they receive. (#20836)
