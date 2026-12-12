# A slang's `methodop` token runs on the slang host

Slang::Tuxic overrides the grammar's `methodop` token so that whitespace may stand between a method
name and its parenthesized arguments (`42.fmt ('%d')`, `self!ready (0, $cf)`). mutsu used to map
that override to a parser mode flag, `spaced_methodop`, which accepted any such whitespace. Any
other `methodop` body was read as the same flag, so the slang's token never ran.

`methodop` is now a lexeme hook, like `identifier` and `pointy-block-starter` (ADR-15762 slice 5).
Where whitespace and a `(` follow a method name, after a `.` or a `!`, the parser asks the slang
host where the slang's token ends, starting at the name. When that match reaches past the `(`, the
parenthesized arguments are the call's. Otherwise the stock "no space allowed" error stands. The
host's base grammar gained what Tuxic's token calls: `args`, `unspace`, `quote`, and rakudo's
`malformed`, `check-variable` and `dotty-non-ident` helpers.

A unit with no such slang asks the host nothing. A Tuxic unit asks it once at each spaced method
call, which costs about 1.2 ms per call in a release build. A cold parse of Text::CSV makes 236
such calls and goes from 0.21 s to 0.85 s. A precompiled Text::CSV loads in 0.08 s, unchanged.
