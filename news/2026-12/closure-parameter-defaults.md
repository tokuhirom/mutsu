# A closure in a parameter default shares the routine's variables

`sub f($n is copy, :&c = { $n++ })` gave the block a copy of `$n`, so neither
the block nor the body saw what the other assigned. A block in a default also
could not call an earlier `&a` parameter: `a()` died, or called a sub of that
name outside the routine. Both now work as in Rakudo. A call that leaves out
such a parameter (`:&by = { .key }`) takes about a tenth fewer instructions.
