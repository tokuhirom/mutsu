# Core methods refuse arguments they do not take

`$h.push(0)` on a variable that holds the `Hash` type object no longer turns it
into an Array: a lone item is warned about, and a key with its value dies, as in
rakudo. `Instant.from-posix(1, 2)`, `"a".IO.parent(1, 2)` and
`5.combinations(1, 2)` fail to resolve, and `BIND-POS`/`BIND-KEY` on a value that
cannot be bound into die with `X::Bind`.

`Blob.join(*)`, `Match.gist($depth)` and `.raku` of a `Capture` with a role mixed
in give rakudo's results.
