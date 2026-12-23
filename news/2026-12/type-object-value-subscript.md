# A subscript on a type object tells a value from a variable

`[...]` on a value that is a type object reads a list of one item in rakudo,
while a variable that holds one has no element yet. mutsu answered `Any` for
both. Now (#23190):

- `HasInt.new.x[0]` and `f()[0]` answer `Int`, and `f()[1]` is an
  `X::OutOfRange`. The compiler records what kind of expression the target is,
  and the subscript asks only when it meets a type object.
- `$t[0]:p`, `:kv`, `:k` and `:v` answer `()` for a type object.
- `$t[0;1]` dies with `X::Multi::NoMatch`.
- `L[Int]` dies with `X::NotParametric` for a subclass `L` of `List`, `Seq` or
  `Map`.
