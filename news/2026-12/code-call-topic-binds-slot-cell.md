# A code-object call on the topic binds the topic's cell, with no name writeback

ADR-19693 stage 4 continues: an rw-capable parameter binds the caller's
container instead of writing back by name at exit.

`for @a { .&g }`, `given $v { .&r }` and `for @a { $code($_) }` used to keep
the loop's `$_` in the env, because the slot-closed topic analysis
(ADR-19613) did not accept a code-object call (`Expr::CallOn`). The callee's
general binder then minted a fresh cell for `$_` and queued a by-name
writeback of `_` (`rw_bindings` `("\s", "_")`), which the loop copied into the
element.

A code-object call with arguments is now accepted, under the same rules as a
method call: its target is held to the same allow-list, and a read-only
topic is no argument of it. The topic then has its slot. When the general
binder binds a writable `for` topic's slot, it takes the element's cell that
the slot holds, or promotes the slot's plain value to a cell in place
(`caller_topic_slot_cell`). The callee writes that cell, and no by-name
writeback is queued. A read-only topic value (`for (1, 2) { .&g }`) still
dies with `X::Assignment::RO`, and `.&r` with `X::Parameter::RW`.

The two remaining `_` sources in the stage-4 inventory are env-held topics:
the mainline's `$_` and a `.map` block's implicit `$_`. ADR-19693 D1 keeps
those `ByName`. The map case exposed a separate wrong answer,
`@a.map({ r($_) })` not writing `@a` (#20826). `for (1, 2) { r($_) }` not
throwing `X::Parameter::RW` is #20827.
