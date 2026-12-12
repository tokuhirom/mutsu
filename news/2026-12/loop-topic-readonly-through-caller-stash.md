# A loop topic stays readonly inside a block that `throws-like` runs

`for (1, 2) { throws-like { r($_) }, X::Parameter::RW }` failed with "code dies" for a
`sub r($s is rw)`: inside the block, the `for` loop's readonly topic read as a writable `Scalar`, so
the `is rw` parameter accepted it (#21216). A plain `sub call(&c) { c() }` got it right.

The readonly state of `$_` lives in a by-name registry that follows the dynamic call stack.
`throws-like` reads `CALLER::`, and a routine that reads a pseudo-stash keeps a `$_` of its own,
which unmarks the name for the duration of its frame, so the block it ran saw the loop topic as
writable. A block already carried its creation scope's topic mark when it *writes* `$_` (#19067); a
block that only *reads* it, and has no `$_` of its own, now carries it too. Blocks that only read
the topic share one record per mark, so creating them allocates nothing extra.
