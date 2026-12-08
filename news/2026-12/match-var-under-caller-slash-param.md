# A routine's `$/` no longer freezes under a caller's `$/` parameter

A routine whose `$/` is a parameter (the action-method idiom
`method term($/) { ... }`) keeps that `$/` across a regex smartmatch, as
rakudo does. mutsu decided this from the readonly registry, which is keyed by
name and follows the dynamic call stack, so a routine *called* from such a
method also looked as if its `$/` were a readonly parameter: every smartmatch
after its first restored the first match, and `~$/` after
`$i ~~ /^ \w/; $i ~~ /^ \w+/` answered the shorter match (#20431, seen in
FindBin-style helpers called from action methods).

The smartmatch now keeps `$/` only when the running routine binds `$/` as its
own slot, or when it runs in a block, whose `$/` is its scope's.
