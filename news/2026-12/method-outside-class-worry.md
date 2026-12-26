# A `method` outside every class is reported

`method m { }` in the mainline, in a `module` or in a `package` declares a
method that no class takes. mutsu now warns about it at compile time, as Rakudo
does: "Useless declaration of a has-scoped method in the mainline. Did you mean
'my method m'?". The same goes for `submethod`, `token`, `rule` and `regex`.
`no worries` silences the warning, and `use fatal` turns it into the compile
error `X::Useless::Declaration`.
