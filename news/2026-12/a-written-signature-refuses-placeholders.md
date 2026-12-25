# A written signature refuses placeholders in every control block

`given 5 -> $x { @_ }` read an empty array and `if 5 -> $x { $^a }` read `True`: only a pointy
block used as a value, and the body of `while`, refused a placeholder next to a written signature.
The blocks of `if`, `elsif`, `else`, `unless`, `with`, `without`, `given`, `for` and `repeat` now
do so too, with `X::Signature::Placeholder`.

`@_` and `%_` stay readable where the code around has made them variables. The search for a stray one
(`ast::stray_placeholders`) now sees every block in the shape it was written in, and a program or
module that holds one is refused before any of it runs, with the line of the placeholder
(`refuse_stray_placeholder`). It used to die at the start of its run.

`sub f { while @_ -> $x { … } }` counts `@_` as the routine's own again: the block that the parser
puts around such a loop to declare `$x` was taken for a block of the program.
