# `EVAL` sees `multi` operators, and calls operators faster

- An operator declared with `multi` is known to the parser of an `EVAL` around it. `multi sub postfix:<¡>(Int $n) {...}; EVAL '3¡'` was a syntax error ("Bogus postfix"); only operators declared with `sub` were known.
- An `EVAL` whose source calls an operator of the program does less work before it runs: the check of the call against the operator's signature reads the declaration instead of making a code object of the operator, and the compiler no longer looks an operator's name up as a type name.
