# `$.attr` binds an `is rw` parameter, and a bound accessor keeps its `where`

`f(x => $.attr)` and `f(($.attr))` with a read-only accessor pass a container of their own to an `is rw` parameter, as in Rakudo; mutsu died with "expects a writable container". A container bound from an attribute (`my $r := $obj.attr`) now checks the attribute's `where` clause, and its errors name the attribute. An accessor argument also reaches the `is rw` parameter of a sub declared inside a routine or a block ([#23360](https://github.com/tokuhirom/mutsu/issues/23360)).
