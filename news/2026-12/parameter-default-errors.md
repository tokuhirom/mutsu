# A parameter's default reports its errors as an argument does

A default that ended in a `Failure` was lost when the routine returned the
parameter: `sub f($x, $y = $x + 1) { $y }; try f("abc")` gave the `Failure`
back and left `$!` empty. `try` now sees it, for a passed argument as well.
A `Failure` bound to an `@` parameter, or to one that coerces (`Int() $y`),
throws its own exception.

A default of the wrong type is checked and worded like an argument:

- At a call the error is `X::TypeCheck::Binding::Parameter` (`Type check failed
  in binding to parameter '$y'; expected Int but got Str ("q")`), and a typed
  `@` or `%` parameter needs a typed container: `Int @y = [1, 2]` is refused,
  `Int @y = Array[Int].new(1, 2)` binds.
- A default known at compile time is refused there: `Default value 'abc' will
  never bind to a parameter of type Int`, with `.got` and `.expected` set. That
  covers `Nil`, type objects, word lists and native types too.
