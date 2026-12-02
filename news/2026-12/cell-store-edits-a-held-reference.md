# A store through a bound container never hands out its cell's slot

A store into a container reached through a `:=`-bound cell (`%h<k>[$i] = v`,
`@a.push`, `%h<k>:delete`, ...) used to edit the cell's slot through a raw
pointer, after releasing the cell's mutex. Another thread reading the slot
under the mutex could see it mid-edit: `Nil` while `Value::with_repr_mut`
vacated the word, or, when the store re-seated the container, the bits of a
value it had just freed. ThreadSanitizer reported 138 such races on
`t/concurrency/concurrent-nested-subscript-store.t` (#18667). In an
unsynchronized program that re-assigned the variable concurrently, the
store's write-back overwrote the new container.

Once a second thread exists, such a store now edits a clone of the cell's
value taken under the mutex (`value::cell_edit`, proposed ADR-18667). Writes
into the container still go through its shared node, under ADR-0068's stripe
locks. A store that changes the value itself (an autovivified or re-seated
container) publishes the new value under the mutex and drops the old one after
releasing it. A racing reader therefore sees the old value or the new one,
each still alive, even in a program that does not synchronize. A
single-threaded program writes the slot in place, as before.

ThreadSanitizer now reports nothing across `t/concurrency`, including the
unsynchronized re-assignment repro. Instruction counts over the whole
benchmark set move by less than 1%.
