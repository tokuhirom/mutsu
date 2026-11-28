# `@!x = ...` stores into the attribute's container

A whole-container assignment to a private aggregate attribute used to replace
the attribute's Array or Hash. Anything that still held the old container (a
`my $y = @!x` taken earlier, the result of the accessor, a `:=` alias) kept
the old contents, where rakudo's `Array.STORE`/`Hash.STORE` fills the same
container. Both store forms now assign into the container the instance's
attribute cell holds: the `SetLocal` form (an attributive parameter's slot,
as in a TWEAK) through its existing container-identity copy, and the by-name
`SetGlobal` form (a plain method body) through the same
`container_rebuild_in_place`.

That made a second bug visible: an attributive `@`/`%` parameter
(`TWEAK(:@!a)`, `BUILD(:%!h)`) bound the caller's own container into the
attribute, so `@!a.push` reached the caller's array. The binding is the
attribute's assignment, so a shared Array or Hash argument is now copied, as
default construction already did.

On top of that, `@!x = <list>` for an untyped array attribute has a store lane
(`vm_attr_array_store_lane.rs`): the class layout marks such a slot
`AttrStoreKind::PlainArray`, and the lane copies the list into the attribute's
container without the general store's cascade. In bench-ctor's
`@!resources = @!resources.map(*.flat)` TWEAK the store went from about 15k to
about 3k instructions; the whole construction from 170.8k to 162.4k (#19399).
