# A refused bind is a compile error

`EVAL '3 := 4'` throws an exception that does `X::Comp` beside `X::Bind`, as rakudo's does (`X::Bind+{X::Comp}`). The same goes for `X::Bind::Rebind` and for a method declared twice (`X::Method::Duplicate`). `$o.m := 3` is refused with these words too; it was "Confused".
