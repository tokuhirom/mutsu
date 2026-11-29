# `.chars` of a short ASCII string scans it once, a word at a time

`.chars` of a string under the grapheme-index cache threshold asks
`is_flat_ascii` whether every byte is its own grapheme: ASCII, and no `\r\n`.
It answered with `is_ascii` and then a `memchr` for CR. For the few dozen
bytes of a name or a message line, each call's set-up cost more than the scan
itself: about 85 Ir went to the `memchr` alone in a `.chars` call in
`bench-class`.

A string shorter than 64 bytes is now scanned once, eight bytes at a time, for
both a high bit and a CR byte (the has-zero-byte test on the word XOR CR).
Longer strings keep the vectorized pair. In a standalone callgrind micro over
the bench's strings, the check drops from about 142 to 94 Ir per call, and a
unit test pins the result against the byte-wise definition at every position
around the word size and the length limit. This is part of #19293.
