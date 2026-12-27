# Core methods read an undefined argument as rakudo does

`"a".IO.add(Any)` made the path `a/(Any)`. An undefined argument of
`IO::Path.add`, `child`, `sibling` and `relative`, of `Match.replace-with`,
`Blob.decode`, `BagHash.grab`, `Version.new` and of `log` or `atan2` on a list
now warns and stands for `""` or `0`, or is refused where rakudo refuses it.

`@a.splice(-> $a, $b { ... })` and `$blob.subbuf(-> $a, $b { ... })` no longer
swallow the error of a block that cannot be called with one argument, and
`unshift` of a native array takes the elements of an `Array` (#25189).
