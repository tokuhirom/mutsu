# `use Test` loads under a quarter of its October cost

A precompilation hit decoded the unit's retained `$*CU` tree, stored in the entry's metadata as a
`Vec<u8>`, one byte at a time: serde's default `Vec<u8>` visitor reads a sequence element by
element, which cost about 1.35M instructions per load of `Test.rakumod`. The field is now written
and read as one byte string (same bincode layout, one copy). The source freshness hash also moved
from SipHash to a fixed-seed foldhash; it runs several times per `use`.

Measured on a release build with a warm cache (callgrind instructions of `use Test; ok 1;` minus an
empty script): 20.62M → 19.17M. That is under #11756's close condition (25% of the 82.5M measured
on 2026-10-04, i.e. 20.6M). `mutsu -e 'use Test'` went 22.55M → 21.19M.
