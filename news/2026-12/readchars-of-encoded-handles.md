# `.readchars` follows the encoding of its handle

`.readchars` of a file opened with `:enc<latin1>`, `ascii`, `windows-125x`,
`windows-932` or `gb18030` read the bytes as UTF-8 and died on the first
character that is not ASCII. `.getc` split the characters of the multi-byte
encodings. Both now read characters of the handle's encoding (#24812).

Also fixed: `$buf[1]:delete` was silently ignored and is refused now; `Range`
and `CALL-ME` of an enum; `x++` on an enum member names the enum;
`Parameter.new(:named)` is optional unless `:mandatory`; `.multi` of a routine
that is no candidate answers `0`.
