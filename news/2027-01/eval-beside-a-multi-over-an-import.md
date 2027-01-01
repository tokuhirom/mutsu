# An `EVAL` beside a `multi` no longer calls the imported sub of its name

`use M; sub f { multi sub q($x) { … }; EVAL("q(7)") }` called the plain `q` that
`M` exports. An `EVAL`, `::('&q')` and `MY::<&q>` now find the routine that the
scope around them declares, as they did for a plain `sub`, and as a call written
out does (#26102).
