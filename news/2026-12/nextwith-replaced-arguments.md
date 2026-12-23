# `nextwith` and `callwith` pick candidates by the original arguments

A redispatch with new arguments now walks the candidates that matched the original call, as Rakudo does, and `nextwith` from a `new`, `push` or `splice` of an `Array` or `List` subclass reaches the native method with those arguments. `self.Array::new(...)` inside such a `new` no longer recurses forever. `push`, `unshift` and a several-argument `append` or `prepend` store a `Seq` without reading it ([#23287](https://github.com/tokuhirom/mutsu/issues/23287)).
