# A `with` over a sigilless container sets up its topic alias with fewer lookups

`bench-json-fast-encode` got 9.7% more expensive in instructions when #20186 made
`with obj { ... }` alias the topic to `obj`'s container: JSON::Fast's `jsonify(\obj)`
runs that `with` on every value it encodes. A callgrind A/B over the two merges in
the range put the whole increase on #20186; #20189's `cmp` change cost 0.1%.

Part of the increase was in setting the alias up on every call:

- **The topic cell's name was derived every time.** The cell already carries the
  caller's variable name (`.VAR.name`) after its first use, yet each call still walked
  the sigilless alias chain to compute the name again. That walk is an env probe, plus
  a `HashSet` and string allocations. It now runs only for a cell that has no name yet.
- **The source's name was looked up by text.** The qualified-name and read-only checks
  looked the source's name up in the symbol table. They now use the slot's pre-interned
  symbol.

On the same base this saves 4.9M of the 24.6M instructions (275.6M against 280.5M).
The rest belongs to the alias itself:

- every `$_` read in the body reads through the shared cell;
- passing `$_` to a sigilless parameter now binds a container.

That remainder is tracked separately.
