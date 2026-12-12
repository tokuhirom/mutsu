# One `ArrayData` store primitive owns the Array `Nil` decay

ADR-19506 slice 1. ADR-0049's rule (a `Nil` stored into an Array element restores the array's
default) was kept by convention at ~57 call sites, and leaked six times. Its node-level part now
has one home, `src/value/array_nil_store.rs`: `ArrayData::nil_store_default` computes the default
(`is default`, native zero, element type object, `Any`; a `List` handle keeps `Nil`),
`store_elem` stores one element through it and `decay_nil_elems` decays a bulk-built node.
`typed_container_default`'s Array arm, the construction-time decay, the whole-variable decay and
the `push`/`append` fast path all go through it. `Array.ASSIGN-POS` is the first writer moved
onto `store_elem`, which fixes `@a.ASSIGN-POS(0, Nil)` storing a raw `Nil`. `native_element_default`
moved to `src/native_types.rs` so the value layer can use it.
