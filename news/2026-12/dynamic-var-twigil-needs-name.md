# `$*` with no name after it is the anonymous `$` and an infix `*`

`$*` starts a dynamic variable only when a name follows it. Otherwise rakudo
reads the anonymous scalar `$` followed by an infix `*`, so
`push($*.channel08bits, ...)` (from Soundn::Tina::WAVParser) is
`push($ * .channel08bits, ...)`. mutsu read `$*` as a dynamic twigil whatever
followed and failed to parse; the twigil now needs a name start after it
(#20464), and Soundn::Tina loads as on rakudo.
