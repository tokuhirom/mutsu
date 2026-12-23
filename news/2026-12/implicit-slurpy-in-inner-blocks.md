# Inner blocks see the `@_` of a routine without a signature

`sub f { (0..@_.end).map({ @_[$_] }) }`, `sub f { if @_ > 1 { @_[1] } }`, `sub f { try @_.elems }`, and an `@_` in a later `do`, `try`, `gather`, `start`, pointy block or `"{...}"` now read the routine's arguments, as in Rakudo. mutsu gave the inner block an empty `@_` of its own, or refused the program ([#23158](https://github.com/tokuhirom/mutsu/issues/23158)).
