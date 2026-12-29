# A role body writes to a variable of the block around it

`{ my @g; role R { @g.push: 1 }; class A does R { }; say @g }` printed `[]`.
The class composes the role at BEGIN time, before the block has run, so the
write went nowhere. The block now starts from the value the body left, as in
Rakudo, for scalars, arrays and hashes (#25492).
