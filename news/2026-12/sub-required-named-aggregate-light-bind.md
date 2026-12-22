# A sub's required `:@x!` / `:%x!` binds on the light call path

A sub with a plain required aggregate named parameter
(`sub total(:@xs!) { ... }`) now takes the light named bind when the call gives
it an Array, List or Hash, as methods already do. The parameter is the caller's
own container. Any other value (a Range, a Seq, a non-Positional) still goes
through the general binder, with the same results and errors (#22600).
