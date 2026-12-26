# Typed SetHash, BagHash and MixHash check every key

`SetHash[Int]`, `BagHash[Int]` and `MixHash[Int]` checked their elements only in
`.new`. Now every way to name a key does, with the error `.new` gives:

- `.set`, `.unset`, `.add` and `.remove`; a list is taken key by key, so the keys
  before the refused one are stored
- `$b<x> = 1`, `$b<x>++`, `$b<x>:delete`, and reading `$b<x>`
- `.ASSIGN-KEY` and `.DELETE-KEY`
- assigning to a variable declared `my %b is BagHash[Int]`

A coercion type such as `SetHash[Int()]` coerces the key instead. The error names
the refused value's own type, as in `expected UInt but got Int (-1)`.
