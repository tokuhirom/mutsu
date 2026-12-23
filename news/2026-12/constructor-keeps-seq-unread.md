# Constructors keep a Seq argument unread

`E.new(v => @a.map({ ... }))` stores the Seq in `$.v` without running its block, and the block runs when `.v` is read, as in Rakudo. The same holds for `.bless`, `.clone`, `Pair.new`, a `BUILD` parameter, a role's `.new` and `%h.push`. An `@` or `%` attribute still reads the elements at once. `(1...*) ~~ Positional` is now False ([#23266](https://github.com/tokuhirom/mutsu/issues/23266)).
