# A CATCH in a package or class body handles the body's exceptions

A `CATCH` or `CONTROL` block written directly in a `package`, `module` or
`class` body now handles an exception thrown by that body's own statements,
as Rakudo does. Before, the block was ignored and the exception escaped the
body, also when a `BEGIN` split the body at compile time (#22352).
