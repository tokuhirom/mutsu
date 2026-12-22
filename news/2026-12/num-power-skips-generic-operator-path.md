# `Num ** Int` skips the generic operator path

`**` with a Num base and an Int or Num exponent used to go through the
junction check, the user-operator lookup, numeric coercion and the
Rat-overflow scope before reaching the shared power routine: about 2,200
instructions for `$x ** 2`. When no user `infix:<**>` exists, those operands
now go straight to the same routine (about 280 instructions), so the answers
are unchanged. Math::NIntegrate's integrands (`sin($x) ** 2`) were the
motivating case.
