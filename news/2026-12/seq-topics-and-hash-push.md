# A `Seq` that no Scalar holds is listed where it is stored

`given @a.map(...) { my @b = $_ }` stored the whole `Seq` as one element, assigning a `Seq` to a slice of a nested container (`%h<a>[0, 1] = @a.map(...)`) stored nothing, and an attribute bound in a signature (`submethod BUILD(:@!a)`) kept a `Seq`, `Range` or `Map` as it was instead of becoming an `Array` or `Hash`. `Hash.push` and `Hash.append` now read their arguments as rakudo's `+values` does: one argument is listed unless it is an item, and several are keys and values themselves.
