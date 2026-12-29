# A `my sub` in a loop body or a branch is cheap to declare when it uses outer variables

`for @list { my sub k($q) { $q + $s }; k($_) }` inside a routine registered `k` in
the program-wide routine table on every pass, with a capture of its surroundings.
It is now a lexical of the block, as a routine without outer variables already was.
A routine of an inner block with the same name as one of the enclosing block no
longer takes over calls made from the enclosing block's other routines.
