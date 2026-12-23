# `.grep` and `.first` bind their callback's parameters

A typed, `where`-constrained or optional parameter of a `.grep` or `.first`
callback is now bound like any parameter: `(1, 2).grep(-> Str $s { True })`
throws the type-check error, and an incomplete last chunk of
`.grep(-> Int $a, Int $b { ... })` reports the missing argument. A writable
parameter (`is rw`, `is raw`, `\a`) of a `.grep` over an array is the element
itself, so writing it changes the array.

`$x minmax= 4` on an undefined `$x` starts at `Inf..-Inf`, as rakudo does, and
the metaoperators (`[&&]`, `X&&`, `Z//`) take a user's own short-circuiting
infix that is in scope.
