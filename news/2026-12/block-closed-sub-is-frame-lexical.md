# A helper sub declared in a block no longer re-registers on every run

A `sub` declared inside a pointy or bare block (`.map(-> $name { sub mapify($v) { ... }; ... })`)
was registered into the global routine table, and rolled back again, on every
run of the block, about 6 us each (#17875). A block's sub that reads no
variable of the block is now a frame lexical of the block, as a routine body's
`my sub` already was, including when `map` compiles the block again for its
inline loop. The issue's benchmark (20k method calls, 3 elements each) went
from 0.63 s to 0.23 s; the same method without the sub takes 0.22 s.
