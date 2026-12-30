# `push: Nil` on an array that a thread has seen

After a `start` had seen an array, `push`, `unshift`, `append` and `prepend`
stored a bare `Nil` in it. They store the array's default now, as they do in a
program without threads: `my @r; await start { @r.push: Nil }; say @r.raku` is
`[Any]`, and an `Int` array gets `Int`.
