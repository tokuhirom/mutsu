# Methods with a computed default are cheaper to call

A method whose omitted parameter has a default that must be computed
(`method m($x, $y = $!attr)`, `:$z = $x + 1`, `&c = { ... }`) now runs on the
same light frame as a method without one, and `$!attr` as a default is read
straight from the invocant. A plain `&c` parameter of a method also refuses an
argument that is no code object, with `X::TypeCheck::Binding::Parameter`, as in
Rakudo; before, `method m(&c)` accepted a number.
