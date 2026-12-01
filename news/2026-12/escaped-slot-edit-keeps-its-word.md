# A chained-subscript store no longer empties the shared container it edits

`%h<k>[$i] = v` from several threads, on a `%h` reached through a shared
container cell, edits the root container's value while holding only the
ADR-0068 stripe. Other threads read that value under the cell's mutex. The
edit went through `Value::with_repr_mut`, which moved the value out of its
place (leaving `Nil`), decoded it, and stored it back. Another storing thread
could read `Nil` from the cell for the length of the edit, or race the
write-back. ThreadSanitizer counted 138 such reports on
`t/concurrency/concurrent-nested-subscript-store.t` (#18667). Where a plain
assignment to the variable landed in that window, the write-back overwrote it.

`with_repr_mut` now keeps the word in place for the kinds whose decode only
moves the payload's ownership (strings, arrays, hashes, objects, container
cells, ...). The decoded representation borrows the ownership while the edit
runs, and the place is written only when the edit changed the word. A store
through the shared node changes nothing, so the place is never written. The
kinds whose decode unpacks a boxed payload (ranges, rationals, mixins, ...)
keep the old path. A drop guard also puts the edited value back if the edit
unwinds, where the old code left `Nil`.

ThreadSanitizer now reports nothing on that file. The unsynchronized
chained-alias repro from #18781 (`$alias[$i] = $n` racing `$holder = [...]`)
went from a debug abort in about 5 of 20 runs to 0 of 20.
