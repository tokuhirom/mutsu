# A slang's object literals no longer make parsing render them in full

The term-origin pass fingerprints every term the parser read, and a
literal's fingerprint hashes its `Value`. For a live object (an `Instance`,
a `Sub`, ...) that hash streams the object's whole `Debug` rendering into
the hasher, and a `Sub` renders its entire body. EEL's slang plants such
objects in the main program's tree, so parsing an EEL test file spent most
of its time formatting them: 62% of a `-c` run of `t/42-cuts.t` (5.0G of
8.2G instructions).

The origin fingerprints (term origins, expression origins and regex-call
origins) now hash at most the first 512 bytes of such a rendering and stop
the formatter there. A collision there can only cost a term its source range.
Every other use of the hash, including the ones that compare hashes to decide
that two declarations are the same, still hashes the full rendering.

`-c t/42-cuts.t` drops from 8.48G to 3.55G instructions (warm, callgrind),
and the full EEL test files run about a second faster each
(t/24-interleave 10.9 s to 8.9 s, release). Refs #17530.
