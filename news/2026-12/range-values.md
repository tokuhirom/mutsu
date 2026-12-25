# Range arithmetic, string ranges and `Range.sum` give Rakudo's values

`Range op Real` keeps exact ends, open ends and the roles mixed into the Range;
a large `Int` or `FatRat` operand no longer turns the Range into its number of
elements. `("z".."Y").List` is empty and `("aa".."bb").List` has its elements.
`.sum` of a fractional or very large Range is computed instead of stopping
after a million elements
([#23726](https://github.com/tokuhirom/mutsu/issues/23726)).
