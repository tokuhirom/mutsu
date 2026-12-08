# `:N[...]` radix lists accept a base beyond 64 bits

The parser read the base of a `:N[digits]` radix list as a `u64`, so
`:18446744073709551616[1,1]` fell back to a Pair and stringified as nothing.
The base is now parsed as an arbitrary-size Int, which `RADIX_LIST` already
handled. Exposed by the roast refresh that dropped the rakudo TODO on
`S02-literals/radix.t`.
