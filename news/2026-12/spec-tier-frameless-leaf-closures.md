# Compiled method bodies call small pure closures without a frame

A method body compiled by the specializing tier (ADR-22739) that calls a code
value, as `&!integrand($x)` or `$f($x)`, used to pay a whole closure frame per
call: the env, the caller frame, the signature bind and the JIT entry cost
about 15k instructions around a body such as `-> $x { sin($x) ** 2 }`.

Such a closure is now compiled once, per chunk, to a short list of leaf ops
when its body reads only its plain positional parameters and numeric
constants, does `+ - * / **` and negation, and calls only built-in
one-argument math routines (`sin`, `exp`, `sqrt`, `abs`, `floor`, ...). The
call runs that list on the interpreter stack, through the same arithmetic and
native-routine code the frame would run. It has no effect, so it runs before
the body commits its buffered stores, and it declines whenever it cannot
reproduce the ordinary call exactly: an argument or an intermediate value that
is not an `Int` or a `Num` (a `Rat`, a big integer, a `Str`), an error, a user
infix operator anywhere in the program, a routine of the same name declared or
imported anywhere, a wrapped or role-composed routine. The ordinary call then
runs as before.
