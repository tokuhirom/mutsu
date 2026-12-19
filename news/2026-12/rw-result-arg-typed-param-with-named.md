# An `is rw` result binds a typed parameter beside a named one

Passing an `is rw` routine's result to a typed positional of a routine that
also takes a named parameter (`sub f(Str $x, :$s)`, `f(r())`) died with
"expected Str but got Str". That binder now unwraps the returned container
before the type check, as the others do. Red's table classes hit this
(#22826, #22827).
