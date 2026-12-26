# Blocks that make pairs are faster

A block that builds a pair (`{ $_ => $k }`, `-> $a { x => $a }`) or asks
`defined $a` now takes the light call. The pair still holds the container of a
captured variable, so a store through `.value` reaches it.
