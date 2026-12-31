# An update in a sub checks the type of the variable

`{ my Real $v = 1; sub f { $v ~= 1 }; f }` dies with `X::TypeCheck::Assignment`
again. The string was stored in the variable.

`($v, $n) = Nil, 1` in a sub dies too when `$v` is a `my Int:D $v` without a
default. It stored the type object.
