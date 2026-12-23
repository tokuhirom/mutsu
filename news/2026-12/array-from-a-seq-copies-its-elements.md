# `.Array` on a Seq no longer writes through to its source

`my \b = @a.grep(...).Array; b[0] = 9` changed `@a`: the new Array took over the element containers that `.grep`,
`.flat`, `.head`, `.values` and other Seqs hand out. `Array.new(@a.flat)` and `%h.values.Array` did the same. A new Array
now stores the values in containers of its own (#23330).

`<seq>.Array` also takes the short call path that `<seq>.join` and `<seq>.flat` already had (#23292).
