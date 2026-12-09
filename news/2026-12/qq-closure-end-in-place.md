# A string closure holding a lone quote character ends at its own brace

`"a{ <'> }b"` failed with "Unable to parse expression in double quotes". The
double-quote parser finds the `}` that closes an interpolated closure with a
brace counter that skips quoted strings. The apostrophe of the word list
`<'>` opens no string, but the counter took it for one and never found the
closer.

When the counter comes up empty, the closure is now parsed in place, as
rakudo parses it, and ends where its statement list ends at a `}`. This was the
load blocker of Typesafe::HTML (REA sweep #20342), whose test suite now matches
rakudo, and Typesafe::XHTML::Writer now loads as well.
