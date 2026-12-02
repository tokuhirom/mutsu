# A module's builtin call past the script's same-named sub gets plain values

A script that declares its own routine under a core name, such as
`sub make`, keeps that routine to itself: a module's `make` still reaches
the builtin. mutsu already resolved the call that way. However, it passed the
builtin the argument's variable reference instead of its value, because some
user routine of that name existed (#19976). So a grammar action's
`make %hash` stored a reference as the `.ast`. Assigning the parse result to a
variable hid the problem, but a subscript or a method call on the result
answered `Nil`.

App::RaCoCo's `t/19-configuration.rakutest` hit this. Its test file declares a
`sub make`, and the module's INI parser builds its result with `make`. The
file now passes, as on rakudo.
