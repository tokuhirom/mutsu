# Closures that return or assign an outer variable are cheaper to call

A block that ends with a variable of an enclosing scope (`{ $x }`), assigns one
(`{ $k++ }`, `-> $y { $k = $y }`), or is called without arguments (`f()`) no
longer sets up the full frame of a routine call.

A `CATCH` block no longer applies the declared type of a `$_` parameter, of the
routine that died, to its own `$_`.
