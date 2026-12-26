# Methods with a `*@args` run compiled

A method that declares `*@args` always ran in a full call frame: neither the
short frame nor the specializing tier took it. Its surplus arguments are now
packed into the array the parameter binds before the call, and from there the
method runs like one with an `@args` parameter.

`$x ~~ Inf | -Inf` below a `use` also stopped a compiled method each time. It
is now checked against the numbers there too, unless an import supplies its
own `|`.
