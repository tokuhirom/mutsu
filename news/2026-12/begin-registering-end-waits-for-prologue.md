# A BEGIN that registers an END waits for the prologue

`{ BEGIN { my $a = 43; END { say $a } } }` could run at parse time once
nothing before it held it back. The `END` it registered then read the wrong
`$a` when the program ended, and so did another block's `END`.
roast's `S04-phasers/end.t` failed this way after #20302 (#20316).

An `END` the body registers outlives the `BEGIN` and reads its lexicals
later, which a parse-time run does not keep. Such a `BEGIN` now waits for the
BEGIN-time prologue, as it did before.
