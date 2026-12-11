# A parse-time `BEGIN` in a package body names its package as `$?PACKAGE`

A `BEGIN` written in a class or package body runs while the parse reads the
body (ADR-20414). Its code was compiled outside any package, so `$?PACKAGE`
there said `GLOBAL`: `class C { BEGIN say $?PACKAGE.^name }` printed
`GLOBAL` where rakudo prints `C`.

The loader now compiles the `BEGIN` in the innermost package whose body the
parse is reading, as the package's own compile does. `Outer::Inner`,
`P::Q` and a top-level `GLOBAL` all match rakudo.

A body `BEGIN` that a prologue effect keeps in the unit's prologue still says
`GLOBAL` (#20998).
