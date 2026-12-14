# Calls of an imported multi family take the dispatch plans

Two costs made a call of a module's exported `proto`/`multi` family several
times slower than the same call of a family declared in the calling file
(#15786).

- A bareword call goes through the lexical import site, which called the
  family's dispatcher value. When the family's name reaches exactly the
  dispatcher's candidates from the caller, that value's call only came back
  to a by-name call, through the general function funnel and the generic
  proto run. The site now leaves such a call to the call op itself, which
  resolves it through the multi dispatch plans as a local family's call.
  A four-argument call of an exported multi went from ~104k to ~58k
  instructions.
- The dispatch plan of a captured dispatcher (a family called from another
  module's role or class, where the name does not reach the candidates)
  gave up its precomputed program whenever one candidate had a
  parameterized type, and then trial-bound every candidate on each call. A
  native `array[T]` parameter is keyed by the argument's own declared type,
  so its verdict is decided once per argument-type key like any nominal
  type. Array::Sorted::Util's `inserts` has 22 candidates, 18 of them on
  native arrays.

Concurrent::PriorityQueue's `t/02-concurrent.rakutest` (64 threads x 500
pushes) went from 21.8 s to 19.3 s on a release build (rakudo 5.3 s).
