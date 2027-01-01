# `await` on a supply block keeps the value emitted just before `done`

`await supply { whenever $other-supply-block { emit $_; done } }` answered
`(Any)` when the other block emitted at once. It answers the last value, like
Rakudo.
