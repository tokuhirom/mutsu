# Unicode bracket pairs delimit `rx`, `m`, `s` and `tr`

Raku quotes with every Unicode bracket pair. mutsu read `rx«…»`, `m「…」`,
`s‹…›` and `tr«…»«…»` with the closing bracket counted as an ordinary
character, so `rx« (\& \w+ ';') »` failed with "Regex not terminated". On
`tr«…»«…»` the parser panicked instead, because its byte scanner indexed into
the middle of the multi-byte delimiter.

The regex constructs now share one delimiter table,
`regex_delim_close`, with the quoting constructs. Every bracket pair there
nests, and any other character closes itself. Transliteration finds the end
of each half by character instead of by byte.

This was the load blocker of Text::Slugify (REA sweep #20342), whose test
suite now matches rakudo.
