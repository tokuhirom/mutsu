# Numeric methods and `cmp` on a type object answer as in Rakudo

`Rat.numerator`, `Int.succ`, `Num.isNaN`, `UInt.Complex` and some hundred other calls of a numeric method on a type object reported "No such method". Each now refuses the undefined invocant with the error Rakudo has for it, or answers what Rakudo answers (`Int.isNaN` is `False`, `Complex.succ` is `1+0i` with a warning). `Str.roots(2)`, `Str.unpolar(1)` and `List.Complex` numify with a warning, `expmod(Int, 2, 3)` dies, and `lsb(Any)` finds no candidate (#23116).

`cmp`, `before`, `after` and `.sort` compare an undefined operand as the empty string, with the usual "uninitialized value" warning, instead of by its type name; `Mu` has no candidate.
