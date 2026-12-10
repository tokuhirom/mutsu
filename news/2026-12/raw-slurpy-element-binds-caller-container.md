# A `*@v is raw` / `+@v is raw` element is the caller's container

An element of a raw slurpy parameter now binds the caller's own container
(ADR-19693 D1, stage 4's B1 slice). A variable argument's slot is promoted to a
shared cell in place through the call-frame record, and an array argument's
elements bind their own in-place containers, so the binder no longer queues a
per-element writeback by name for them.

That fixes three wrong answers the exit-time writeback gave by construction:
the caller did not see a `*@v is raw` write made while the call was still
running, and a write made by a `start` block or a closure inside the callee
was lost (`sub f(+@v is raw) { my &g = { @v[0] = 99 }; g() }` left the caller's
variable untouched). `t/routines/signature/sub-variadic-param-is-raw-writes-through.t`
pins rakudo's answers.
