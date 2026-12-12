# A prologue BEGIN sees a parameter's declared type

A nested `BEGIN` that the loader keeps in the BEGIN-time prologue now sees a
routine parameter as its declaration makes it look at BEGIN time, as a
parse-time one already did: `Int $p` holds `Int`, `Int &cb` holds
`Callable[Int]` (a smiley kept, `Callable[Str:D]`), `Int @a` holds
`Array[Int].new()` and `Int %h` an empty `Int` hash. The lift used to copy
every parameter in as an untyped `my`, which read as `Any` or plain
`Callable`. The parameter scope now records each parameter's nominal type,
and the copied-in declaration repeats it (#20808).
