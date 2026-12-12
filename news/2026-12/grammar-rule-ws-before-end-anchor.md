# A grammar `rule` treats whitespace before `$` as sigspace

In a `rule`, whitespace after an atom is significant and becomes `<.ws>`; that
holds before the `$`/`$$` anchors too, so rakudo's `rule TOP { ^ ... '</html>' $ }`
consumes a trailing newline (and `rule { ^ 'a'$ }`, written without the space,
does not). mutsu lowered grammar `rule` declarations through a whitespace
rewrite that skipped the `<.ws>` before a `$` anchor, so such a `TOP` rejected
any input ending in a newline. Parse::Selenese, whose grammar is written that
way, now parses its test documents and passes all its tests (#21483).
