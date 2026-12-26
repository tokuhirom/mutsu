# The examples of the Raku documentation print what rakudo prints

The code examples of `raku-doc` were run with rakudo and with mutsu, and the
differences were sorted out. Of 992 programs, 731 gave the same output before.
These are the changes:

- A compile error shows the source as rakudo does, and an error about a missing
  semicolon or an unexpected block points at the right line.
- A runtime error in a call inside a bare block, an `if` or a loop names the
  line of the call. It named the line where the block starts.
- An undefined value that is used as a hash key, by `s///`, by `eq` and its
  relatives, by `print` or by `Grammar.parse` warns with the name of the
  variable and the right line. Some of these did not warn.
- `%h{$undefined}{$undefined}{$undefined} = 1` used the key `(Any)`. It is the
  empty string now, as on the other levels.
- `eager @lazy` reads the array to its end, `[Z] @rows` with a single row zips
  the elements of that row, and `Int.new` of a mixin makes a plain `Int`.
