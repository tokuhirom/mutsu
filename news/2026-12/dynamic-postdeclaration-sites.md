# `X::Dynamic::Postdeclaration` sees every use in the scope

`try $*t; my $*t = 3` is refused at compile time, as `$*t; my $*t = 3` already
was. The same holds for `do`, `gather`, `start`, `once`, `END` and `INIT` over a
bare statement, for `$*t` interpolated in a regex, and for a parameter's default
when the routine's body declares the variable. The error is reported under the
`===SORRY!===` header.
