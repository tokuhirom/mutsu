# An untyped parameter takes `Mu` and a junction in a match again

`\(Mu) ~~ :($a)` and `\(any(1, 2)) ~~ &f.signature` are `True` where the
parameter has no type: a sub's or a pointy block's untyped parameter was held to
`Any` when a capture was matched against its signature. A role with a required
named parameter (`role K[:$z!]`) can no longer be mixed in without it, and
`.Capture` of a block or an anonymous sub names the code in its error instead of
showing an empty text.
