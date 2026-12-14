# `try { $*X || $default }` no longer dies on an undeclared dynamic variable

Since the BDD::Behave fix, reading an undeclared dynamic variable inside a `try` threw
at once, even as the operand of `||`, `//`, `if` or prefix `?`. Rakudo exempts those
operands, as it does for any call result. Such a read is now fatalized by the same
compile-time rule as a call result, so `try { require ::($*FEQLIB || 'Default') }`
works again. A plain read inside a `try` still throws X::Dynamic::NotFound. This fixes
Operator::feq `t/basic.t`. Fixes #22167.
