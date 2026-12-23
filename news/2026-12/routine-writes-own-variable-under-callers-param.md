# A nested routine can write its variable when the caller has a parameter of the same name

`sub a { my $x = 1; my sub g { $x++ }; my sub h($x) { g }; h(5); $x }` died with "Cannot assign to a readonly variable or a value": the read-only mark of `h`'s parameter `$x` was taken for the enclosing routine's `$x`. A write to a captured variable now asks the variable's own binding, for `=`, `++`, `~=`, `.=`, `//=`, `s///`, list assignment, `:=` and `is rw` arguments alike. Read-only parameters and variables bound to a value still refuse the write.
