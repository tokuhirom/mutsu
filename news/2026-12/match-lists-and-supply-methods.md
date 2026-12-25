# A `Match` hypers over its captures, and a `Supply` answers its list's methods

- `$/».Str`, `~<<$/`, `$/.deepmap(...)`, `.nodemap` and `.duckmap` walk the
  positional captures of a `Match`; they used to take the match as one value.
- Smartmatching against a number reads a string or a `Match` the way `.Numeric`
  does: `$/ ~~ 5` was False for a match of `"5"`, and `"0x10" ~~ 16`,
  `"1/2" ~~ 0.5`, `"1_0" ~~ 10` and `"" ~~ 0` were False too.
- `Supply` and `Channel` answer the methods of their list: `.sum`, `.join`,
  `.pairs`, `.kv`, `.Set`, `.deepmap`, hypers, and for a `Channel` also
  `.sort`, `.reverse`, `.max`, `.head`, ... They were missing, or took the
  supply as one element. `for supply { ... }` runs over the emitted values.
- `Supply.batch` without a size makes batches of one value.
- An index outside a `Uni` is an `X::OutOfRange` Failure, not `Nil`.
- `Str.samespace` exists.
- `Junction.new("foo", ...)` refuses the unknown type, and `Channel.fail` on a
  closed channel does nothing.
