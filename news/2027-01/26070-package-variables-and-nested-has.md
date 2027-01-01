# A rebound `our @z` is seen by the whole package, and a role declares the `has` of its blocks

`class K { our @z; method h { @z := [7] }; method g { @z } }` rebound `@z` for
`h` alone; `g` kept the old array. Arrays and hashes now follow the scalars
(#26070).

An attribute declared in a block of a role body (`role R { { my $n = 3; has $.a
= $n } }`) did not exist. The role has it now, its default reads the variables
of the block, and a default in a block may use the other attributes (`{ has $.b
= $!a + 1 }`), which was refused.

`C.new but R` and `$obj does R` gave an attribute of `R` whose default reads a
variable of the role's body (`role R { my $v = 3; has $.a = $v }`) the value
`Any`. The default now runs in the scope of the body, as it does for a class
that composes the role.
