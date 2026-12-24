# Stores through symbolic names reach the variable

`$::('OUTER::d') = 3` and `$::("MY::$name") = 3` were lost, `@::($name) = 3, 4`
stored a List in the array's place, `$::($name) = "x"` on a `my Int` skipped the
type check, and `$::($name)++` and `$::($name) += 1` died. Each is now the store
to the variable the name spells. `OUR::{$key} = 3` and `DYNAMIC::{$key} = 3`
store as well.

The value of `my ($x, ($y, $z))` is the nested list `(Any, (Any, Any))`.
