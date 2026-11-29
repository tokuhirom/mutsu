# A twiddled clone's `@`/`%` attribute detaches on its next whole assignment

`$obj.clone(:attr(v))` now matches rakudo for `@`/`%` attributes. A `push` or an
element write through either object still shows in the other. A whole
assignment (`@!lines = ()`, `$obj.lines = ...`) gives the assigned object an
attribute container of its own.

rakudo gets this because a twiddled `Mu.clone` runs `nqp::clone` on every
attribute, which leaves two container objects over one element buffer. In mutsu
an `Array`/`Hash` value is its own storage, so both objects keep the same
container. A twiddled clone marks the slot in both objects
(`src/value/attr_detach.rs`), and the next whole assignment through a marked slot
stores a fresh container instead of refilling the shared one. A clone without
twiddles shares the attribute outright, as before.

Data::Dump::Tree depends on the detaching half. Each dump runs
`self.clone(|%opts)` and then resets `@!renderings`. Since main started refilling
an attribute's container in place on a whole assignment, that reset wiped the
blocks a sibling clone had already returned, and `t/04_flat.rakutest` passed 5
of its 23 tests. It passes all 23 again, as on rakudo. JSON::RPC's
`self.clone(:is_batch)`, which pushes onto the shared `@!stack`, depends on the
sharing half.
