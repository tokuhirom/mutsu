# A `given`/`with` topic lives in a frame slot

`given EXPR { ... }`, `with EXPR { ... }`, `do given` and the statement-modifier forms used to bind
`$_` by name in the frame's `Env`: the `Given` op inserted it, every `$_` read in the body probed the
env by name (`GetGlobal`), and the exit restored the outer binding and wrote the topic back to its
source. In a light call frame that insert is the write that allocates the env overlay.

Following [ADR-19613](../../docs/adr/19613-given-topic-in-a-frame-slot.md), the compiler now proves,
with an allow-list scan (`src/compiler/given_topic_slot.rs`), that a body reads `$_` only through
compiled code: no `when`/`default`, no regex, substitution or smartmatch against the topic, no
closure, `EVAL`, `CALLER::` or `succeed`, and no write to `$_`. Such a body gets a fresh local slot
for its `$_`, every read is a `GetLocal`, and the op (`src/vm/vm_given_topic_slot.rs`) stores the
topic in the slot and binds nothing by name. A `given $x` topic is `$x`'s shared cell (#19612), so a
call that writes through `$_` still reaches `$x`. Any other body keeps the env path.

JSON::Fast's `jsonify` runs one `with obj { ... }` per encoded value, and all six topicalizers in the
module now take the slot path.
