# Receiver classification is one named step

Deciding which value a method call is made on, when its receiver is a
container (a `.VAR` view, an element cell, an itemized `Scalar`, a deferred
hash-entry token, a `Proxy`), was written inline in each of the VM's two
call-method ops, as lists of method names (`VAR`, `WHAT | ^name`,
`raku | gist`, `ACCEPTS | combinations | int-bounds`, the pseudo-methods, the
methods a `Proxy` answers without fetching). It now lives in
`src/vm/vm_receiver_classify.rs` (ADR-21132 D5): the ops call
`classify_call_receiver` / `classify_mut_call_receiver` and ask named
questions (`reflects_container`, `is_pseudo_method`, `answers_without_fetch`,
`renders_itemization`), and the two copies of each list are one. No behaviour
changes.

Part of #11276 and #21132 (D6 condition 2).
