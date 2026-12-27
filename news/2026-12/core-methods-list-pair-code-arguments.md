# Core methods given a list, a pair or a block

`classify` and `categorize` follow rakudo's rules for nested buckets, a native
array stays native under `deepmap`, `flat`, `base`, `isa` and the positional
methods read a list as rakudo does, and `Date.new`, `Duration.new`,
`IO::Path.new`, `grab`, `extension` and others refuse a pair or a block.
`BIND-POS` no longer changes a `List` (#25115).
