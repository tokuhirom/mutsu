# A regex literal's BEGIN no longer runs again on the text-compiled paths

A `BEGIN` in a code block of a regex literal ran once at parse time, but the
`:g` matcher (`m:g//`, `.match(…, :g)`) and an `<$r>` interpolation compile
the code blocks from the pattern *text*, which still spelled the `BEGIN`: it
ran again on every match (#20868). `say "xxx" ~~ m:g/ x { BEGIN say "hi" } /`
printed `hi` four times; it now prints it once, as rakudo does.

The nested-BEGIN lift already took a lifted `BEGIN` out of a `token`/`rule`
declaration's text (#12812). It now does the same for a regex literal
(`Expr::RegexLiteral` / `Expr::MatchRegexTree`): the lifted statements leave
the value's pattern text and source tree together. `.gist`/`.raku` keep
showing the pattern as written, through the declared source of a plain
literal and a new `display_pattern` on an adverbed one.
