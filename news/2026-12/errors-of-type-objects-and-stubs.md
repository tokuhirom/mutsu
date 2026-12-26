# `close($channel)`, and errors that say what was wrong

`close` takes a `Channel`, and calls a handle subclass's own `close`. A method of a
built-in class called on the type object (`Channel.send(1)`, `Pair.key`,
`Promise.keep`) fails with Rakudo's error about the invocant instead of "No such
method". `...` and `!!!` keep the value they are given as the message, and their
backtrace names the routine they stand in. `warn Any` also warns about the
uninitialized value, and `open`, `copy`, `mkdir`, `slurp`, `dir` and others refuse
extra arguments.
