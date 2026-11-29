# TRIR runs `nqp::create` as a typed op

`nqp::create` in a TRIR-accepted routine used to go through the generic
`nqp::` dispatch: an argument vector, the queue-op probe, a string match on the
op name and the never-observes check. JSON::Fast's string decoder creates an
`NFD`/`Uni` per escaped string slice, so `bench-json-fast-decode` made about
680k such calls per 3000 decodes.

TRIR now has a typed `CreateO` op that pops the type off the boxed bank and
calls the same `Interpreter::nqp_create` body the `nqp::` table runs. The lazy
frame materialization check uses a per-symbol memo (`create_never_observes`)
instead of re-matching the type name on every call, and the uninstantiable-class
check is skipped outright while no class is registered as uninstantiable.

`UniData.form` is now a `Cow<'static, str>`, so creating a codepoint store of a
core normalization form borrows its name instead of allocating a `String`.

Pinned by `t/vm/codegen/adr0112-trir-create-op.t` (every normalization form, an
IterationBuffer bound into an Array, bare user-class allocation, distinct
objects; TRIR on == TRIR off == rakudo's transcript).
