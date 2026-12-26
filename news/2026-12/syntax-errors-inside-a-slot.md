# Syntax errors inside a parameter default, an array or a regex say what is wrong

A mistake such as `"\d"` in a nested expression is now reported as itself
(`Unrecognized backslash sequence: '\d'`), where mutsu used to blame the construct
around it. This holds for the default of a parameter, a type parameter of a role, a
return value, the operands of a reduction, the elements of `[…]`, the right side of
`@a[0] ~= …`, `$(…)` and `@(…)[]` in a string, and the code in a regex
(`/$(…)/`, `/<foo(…)>/`, `/:my $x = …; …/`), which showed an internal message.
