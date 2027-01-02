# A package's sub hides a code variable of the file

With a `my &f` in the file, a call of `f()` inside a module, class, role or
grammar that declares its own `sub f` called the file's variable, and a class
died with "Redeclaration of routine 'f'". The nearer `sub` is called now, also
through `&f`, in an `EVAL` and in the code of a token.

`&OUR::f` and `&GLOBAL::f` now find only what is declared `our`; a plain
`sub f` or `my &f` is not a symbol of the package.

A `constant` that an `EVAL` in a sub declares is found by a further `EVAL` in
it again, also beside a constant of that name in the file.
