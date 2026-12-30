# `&!f($y)` with a block that assigns `$_`

Calling a code attribute with a variable, where the block writes to `$_`, ended
in an internal error once the method had been called a few hundred times.
