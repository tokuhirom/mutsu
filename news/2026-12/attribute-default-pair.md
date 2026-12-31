# A pair as an attribute default is a value; augmented Array keeps its type

- `has $.p = k => 3` gives an ordinary pair. `say $obj.p` printed an empty line, because the value still counted as a named argument. The same for `is default(k => 3)`, `$!p := k => 3` and the attributes of roles.
- After `augment class Array` or `augment class Hash`, `Array[Int].new` and `Hash[Int].new` keep their element type and check it.
