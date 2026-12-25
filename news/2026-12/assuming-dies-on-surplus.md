# `.assuming` dies when the code cannot take its arguments

`&f.assuming(...)` throws "Too many positionals", "Unexpected name" or
`X::TypeCheck::Binding::Parameter`, as Rakudo does, instead of answering a code
object with a `Failure` mixed in or accepting the arguments. A second
`.assuming` fills the places that `*` left open first:
`&f.assuming(*, 2).assuming(1)` is `f(1, 2)`.

An object matches a number or a string through a `.Numeric` or `.Str` that is
an attribute accessor, and `minmax` keeps the allomorphs that a Range was
written with.
