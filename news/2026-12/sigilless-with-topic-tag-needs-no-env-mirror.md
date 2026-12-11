# A sigilless parameter that a `with` topicalizes no longer mirrors into the env

JSON::Fast's `jsonify(\obj) { with obj { ... } }` runs once per encoded value.
The `with` compiles its topic to `TagContainerRef("\obj", Some(slot))` and then
`Given`, and `compute_needs_env_sync` counted every such tag as a by-name read
of `obj`. So the parameter's slot was mirrored into the env on every call: the
light binder allocated the frame's env overlay, inserted `\obj`, and kept the
parameter's readonly verdict as an env marker that the topicalizer then looked
up by walking the env chain.

The topicalizer does not need the name: `given_topic_alias_cell` takes the
slot's content (the caller's cell for a container argument) and asks the
readonly verdict through `name_is_readonly_binding_for`, which the frame's
record answers for a lean sigilless slot (#19455). A tag that carries its slot
and feeds the `Given`/`GivenEnter` right after it (and is not a pointy form)
no longer counts as a by-name access (`src/opcode/sigilless_given_tag.rs`).

One by-name path did depend on the mirror. The statement-form `given` recorded
the sigilless source as `topic_source_var`, and an assignment to `$_` wrote the
new value back to that name, env and slot. With the env holding the same cell
the slot write was skipped; without the mirror it replaced the parameter's
cell with the bare value, so a second `with o` in the same call saw a
read-only value topic. The captured cell *is* the topic, so writes through `$_`
already land in it, as on the slot-topic path, which records no source name
either; the statement form now does the same for a sigilless source whose cell
it captured.

Encode workload (60 vs 20 encodes of the `bench-json-fast-encode` document,
profiling build, callgrind, warm module cache, paired A/B): **4,092,649 →
3,946,534 Ir per encode (-3.6%)**. Refs #20411; its close condition
(`bench-json-fast-encode@section+jit` below 1.0x rakudo) is not met.
