# A `class x` in a block hides an outer `\x`

Inside a block that declares a `class`, `role`, `module`, `enum` or `subset`
without `my`, the bare name still meant a sigilless `my \x` around the block:
`x.^name` said `Int`. It now names the type until the block ends, as a `my
class x` already did
([#24254](https://github.com/tokuhirom/mutsu/issues/24254)).
