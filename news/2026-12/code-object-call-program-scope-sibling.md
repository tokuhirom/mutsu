# A routine called through its code object calls its siblings as fast as a direct call

Calling a routine through its code object was much slower than calling it by
name. With `my &w = &work; w()`, a `work` whose loop called another
program-scope sub `inc` ran about 270 times slower: 6.4 s against 0.023 s.
`Thread.start(&work)` was slow the same way.

Reading `&work` builds a code object that closes over the scope declaring the
routine. It also bound every sibling routine the body names, so a
block-declared `sub a { b() }` keeps the `b` of its own loop iteration
(#13037). At the program scope that binding changes nothing: the program's
top level runs once, and the registry keeps its routines for the whole run.
The binding still sent every `inc(...)` in the body through the
code-variable call path. That path takes no fast call, no sub kernel and no
loop kernel.

A sibling declared at the program scope is now left to ordinary by-name
resolution. A block-declared sibling still binds the activation it was
declared in. #19928.
