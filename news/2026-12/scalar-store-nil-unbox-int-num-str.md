# Storing `Nil` or a type object into a native scalar fails the unbox

`my int $x = 1; $x = Nil` silently stored `0` (and `""` / `0e0` for `str` /
`num`), and `$x = Int` stored the type object. A native slot holds no type
object, so rakudo refuses both: "Cannot unbox a type object (Nil) to int.",
"... to an unsigned int." for the unsigned types, "... to a num." and
"... to a str.". The declaration form already raised. The plain store and the
by-name store a closure makes now refuse too, and leave the variable's value
unchanged. A declaration with no initializer (`my int $x;`, or an imported
native alias such as `my MyByte $v;`) still defaults to zero (#21396).
