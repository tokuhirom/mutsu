# A routine with a named parameter and closures stays on the light call path

ADR-20479's first slice. A routine whose body contains closures (a block, a
`gather`, a `.map({...})` argument) and has a named parameter always took the
full call path. That cost about 23k instructions per call, even on calls that
never create the closure. The positional-light path already served such
bodies in a frame of its own (#17497): the frame gets its own env root, and
the routine is named on it as a closure's `return` target. That step is now
one shared helper, and the light-named path uses it too.

The light-named path also binds a named parameter whose default is an
earlier positional parameter (`Int :$target = $n`). It copies that slot's
value and checks it like a passed value, as long as the types always match.

Effect:
- a closure-bearing routine with a named parameter drops from 23.4k to 9.9k
  instructions per call;
- Math::Sequences' `strict-partitions(38)` drops from 2.214G to 2.151G
  instructions (#19680), and no longer reaches the general binder.
