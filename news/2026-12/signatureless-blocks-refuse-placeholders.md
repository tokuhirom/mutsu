# Blocks without arguments refuse `@_`, `%_` and `$^a` at compile time

The blocks of `default`, `CATCH`, `CONTROL`, phasers, `quietly`, `sink`,
`eager` and `react`, the body of a class or package, and a block inside a
string take no arguments. A placeholder in one of them is now refused while the
program is compiled, as rakudo does (#24108). `@_` there still means the
arguments of the routine around it when that routine has read them.

Also:

- `{ @_ = 7, 8 }(1)`: `@_` of a block called where it is written is an `Array`
  (it was a `List`).
- `given $_ { $_ = 7 }` keeps the new value after the block.
- `my $q := $v` binds the `$v` of the scope it is written in, also when an outer
  `$v` is read by a sub.
