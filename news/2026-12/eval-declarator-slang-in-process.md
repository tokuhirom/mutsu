# An `EVAL`'s declarator slang runs in process

A declarator slang `use`d inside an `EVAL` now runs its actions in the interpreter that runs the
`EVAL`, while the `EVAL`'s code parses. Each package of that code composes when the parser closes
its body, as the program's and a module's packages already do (ADR-19959). Before, such a slang
started the separate slang activation interpreter, and the `EVAL`'s run replayed its actions.

The package is declared in the package the `EVAL` runs in. Its methods see the `EVAL`'s outer
lexicals, and the frame that called the `EVAL` is left as it was. The `EVAL`'s redeclaration check
takes a package its own parse composed for the declaration itself, so a later `EVAL` that declares
the same package is still an `X::Redeclaration`.
