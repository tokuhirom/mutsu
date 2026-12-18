# Built-in methods on an expression's Hash or Array take the site lane

A method call on a value an expression produced, such as
`$t.children.keys` or `$t.list.push: 4`, compiles to `CallMethod`. That
opcode's method-table lane admitted only immutable scalars and `Match`
values, so a `Hash`, `Array` or `List` receiver ran the whole probe chain
before the native method answered. That chain includes the Seq handling,
the role and storage delegates, and the protocol steps. The same call on a
variable took the lane and cost a third as much.

The lane now admits plain (non-lazy, non-shaped) `Hash`, `Array` and `List`
receivers as well. It keeps every guard the variable lane has: a user
`^find_method`, a wrap chain, a role mixed into the receiver, a subclass or
augmented method, and the names the full path must see (`map`, `grep`,
`first`, `.perl`). In debug builds, every pure answer is still checked
against the full path.

`for $t.children.keys` went from 25.4k to 17.3k instructions per loop, and
`$t.children.elems` from 13.5k to 7.8k. The trie `merge` in Anton's
Trie-creation benchmark (#21074, #22596) runs both shapes on every call.
