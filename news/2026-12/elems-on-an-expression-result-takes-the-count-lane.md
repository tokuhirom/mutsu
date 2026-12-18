# `.elems` on an accessor's or call's result takes the count lane

`.elems` and `.end` on an array held in a variable (`@a.elems`) already took a
short lane in `CallMethodMut` (`try_array_count_lane`). That lane reaches the
native method directly, skipping the general dispatch's receiver probes.

The same call on a value that an expression produced, such as
`$node.children.elems` or `$t1.children.elems < $t2.children.elems`, compiles
to `CallMethod` instead. That opcode ran the whole probe chain first: the
sequence-role delegate, the protocol steps, the native-backing and
hash-storage delegates, Seq consumption, and others. A call cost about 12k
instructions, against 2k for `%h.elems`.

`CallMethod` now tries the same lane. The lane also accepts a `Hash` receiver
now, not only an `Array`. It keeps every guard it had: a lazy array, a user
`^find_method`, a wrap chain, and an augmented or subclass `elems` all still go
through the general path.

Found in Anton's Trie-creation benchmark (#21074). Its trie `merge` compares
the two tries' child counts on every call.
