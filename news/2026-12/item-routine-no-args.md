# `item()` with no arguments is an itemized empty List

`item()` returned `Nil`, because the zero-argument call shared the
one-argument branch and supplied `Nil` before itemizing it. Rakudo's
`multi sub item(*@a)` answers an itemized empty List, `$( )`, and so does
mutsu now (#22282).
