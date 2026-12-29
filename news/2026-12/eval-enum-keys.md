# The keys of a `my enum` in an `EVAL` end with it

`EVAL 'my enum E <O P>'` left `O`, `P` and `E::O` behind: a later `EVAL 'O'`
found the key, `my class O { }` there was still the enum's key, and a key of the
same name in the program was replaced for good. They go with the `EVAL` now, as
its other `my` names do (#25444). Errors that are found after the parse of an
`EVAL` ("Undeclared routine", a call that "will never work") name the unit as
`EVAL_0`, without the current directory, as in rakudo.
