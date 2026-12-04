# A threaded `push` onto an attribute or parameter array runs its row directly

Once a program has started a thread, an `@x.push(v)` whose receiver is not a
plain lexical `@name` (an attribute `@!xs`, a parameter's container, an array
held by value) is not taken by the shared store's name lane. The VM sent every
such push to the by-name dispatcher. In the slow-path survey (#20195) that was
the busiest `src/vm` site: 291,600 calls from 106 files.

An `Array` receiver now runs `Array.push`'s method-table row directly
(`native_array_storage_mut`). That is the same row the by-name path ends in.
The row appends through the array's shared node, and its one entry
(`invoke_mut`) takes the container-structure lock while mutator threads live
(ADR-0068 §4). A push racing in from another thread is therefore excluded
exactly as before.

The declared element type and a native int array's wrapping are still applied
ahead of the dispatch. A user `push` override on `Array`, and every other
receiver (a `Hash`, a user class), keep the by-name dispatcher.

`t/concurrency/concurrent-param-container-mutation.t` went from 2.55 s to
2.00 s with a release build.
