# List operations follow Rakudo in corner cases RakuLaws found

A slice assignment over several dimensions spreads its right side: `@a[0,1;0,1]
= 1..4` fills the four elements, also in a shaped array, whose element type is
now checked. A `Seq` or a `gather` used as a subscript in an assignment is a
list of keys, as it already was in a read. A hyper operator over an empty
operand answers an empty list of the operand's own kind.

- `rotor` ignores the gap of an empty sublist and answers a trailing empty one.
  A lone `rotor(0)` throws, and out-of-range gaps have Rakudo's messages.
- `max`, `min` and `sort` order two `NumStr`s as numbers.
- `sort(5)` and `sort(%h)` work; they answered `Nil`.
- A `Slip` returned to `deepmap` flattens into the enclosing list.
- `.hyper.grep` and `.race.grep` honour `:k`, `:kv` and `:p`.
- `my %h{Any} = 2 => 1, 2.0 => 3` keeps both keys.
- `classify-list` and `categorize-list` refuse a lazy list.
- `.fmt` of a `Set`, `Bag` or `Mix` formats its pairs, one per line, and
  `FatRat.Real` is a `FatRat`.
