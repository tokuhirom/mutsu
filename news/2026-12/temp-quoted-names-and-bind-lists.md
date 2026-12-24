# `:=` takes the whole list, and `temp $obj."$name"()` parses

`@a[@i] := 8, 9`, `%h<k> := 1, 2` and `f($x := 1, 2)` bind the whole comma list,
as Rakudo does; only the first item was bound before. A list assignment written
as an argument takes its list and its sequence: `f(@a = 1, 2 ... 5)`.

`temp $obj."$name"() = 5` and `let $obj."$name"()` save and restore the accessor,
and `$obj."$name"() += 1` writes through it instead of dying with "Cannot modify
an immutable value".

`Int && given($x)` calls a sub that is named like a statement keyword.
