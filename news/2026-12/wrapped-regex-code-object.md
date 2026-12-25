# Matching against `&g` runs the wrappers of the regex

After `&g.wrap(...)` on a named regex, a `<g>` call ran the wrapper but
`$x ~~ &g` and `$x.match(&g)` matched the bare regex. Both now go through the
wrapper, which gets one cursor at the start of the string and whose `callsame`
does the whole match (#24241).
