# A slang's object literals no longer make parsing render them in full

The term-origin pass fingerprints every term the parser read, and a
literal's fingerprint hashes its `Value`. For a live object (an `Instance`,
a `Sub`, ...) that hash used to stream the object's whole `Debug` rendering
into the hasher, and a `Sub` renders its entire body. EEL's slang plants
such objects in the main program's tree, so parsing an EEL test file spent
most of its time formatting them: 62% of a `-c` run of
`t/42-cuts.t` (5.0G of 8.2G instructions).

The fallback now hashes at most the first 512 bytes of the rendering and
stops the formatter there. `-c t/42-cuts.t` drops from 8.48G to 3.55G
instructions (warm, callgrind), and the full EEL test files run about a
second faster each (t/24-interleave 10.9 s to 8.9 s, release). Refs #17530.
