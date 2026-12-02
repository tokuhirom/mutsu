# A cycle behind a once-shared `Seq` is reclaimed

`$obj.g = gather { take $obj }` makes a cycle that runs through the `Seq`. When the
same `Seq` was also held somewhere else at a collect, the collector could not trace
through it: a wrapper shared by two holders would report its edges twice. So the
collector treated the cycle as live, which was correct then. When the other holder
let the `Seq` go later, though, that was a plain reference-count decrement, and
nothing offered the cycle to the collector again. Every such object stayed in memory,
its `DESTROY` unrun, until the program ended. The same held for a `Slip`, a
`Junction`, and the other value wrappers without a collector node of their own.

The collector now remembers a node whose trace stopped at a shared wrapper. A later
collect offers it again once that wrapper has a single holder. The record holds weak
handles keyed by node, so it never grows past the number of live nodes. Running code
pays nothing for it, and each collect checks one count per remembered node.
