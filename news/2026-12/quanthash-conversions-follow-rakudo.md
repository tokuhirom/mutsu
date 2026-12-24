# Sets, Bags and Mixes convert, step and match as in Rakudo

The six quant hashes now agree with Rakudo in many places where a value moves
between them, or between them and a list, a hash or a range
([#23503](https://github.com/tokuhirom/mutsu/issues/23503)).

- **Weights.** The value of a pair is its weight in every conversion:
  `(e => "meow").Set` has `e`, `(e => "3").Bag` has it three times, and
  `(e => "meow").Bag` throws `X::Str::Numeric`. An itemized pair counts as a
  pair. `bag(a => 2)` is refused, because `bag` has no such named argument.
- **Types.** An empty one keeps the type it was made from, `Set[Str].new("a")`
  shows its element type in `.raku`, `.gist` and `.^name`, and
  `.isa(Set[Str])` is true. `my SetHash %h` is a `Hash` of SetHashes, whose
  elements come to be SetHashes on their first store. `my %h is SetHash[Int]`
  takes `Int` elements.
- **Steps and stores.** `$bag-hash»++` and `++«$bag-hash` step the object in
  place. A store through `.pairs`, `.values` or `.kv` reaches the weight, also
  when a routine gets the value of the pair. A `SetHash` type object passed to
  an `is rw` parameter comes to be a `SetHash`, not a `Hash`.
- **Set operators.** A range has the values that it steps through, so
  `50 (elem) (41.5..50)` is false. A `Failure` as an operand is thrown.
- **Matching and `.fmt`.** A Bag or a Mix matches a Set with the same keys. A
  format with one directive takes the keys only.

`{ .key xx .value }` in a `map` block now repeats the key. It used to answer the
pair itself.

Two more fixes came out of this. `|(42 => 1)` in a list keeps the `Int` key of the
pair. `$a, $b Z(&) $c, $d` with lists in the variables combines `$a` with `$c` and
`$b` with `$d`; mutsu took the elements of `$b` as a third operand.
