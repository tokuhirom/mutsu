# An `EVAL` in a sub no longer uses the variables of the block that calls it

`{ my $q = 1; sub f { EVAL '$q++; $q' }; { my $q = 50; say f } }` printed 51 and changed the wrong number. The string now means the variables around the sub, for subs of a file, of a block and of a routine, and in closures, `.map` blocks and `start` blocks of such a sub.
