# `classify` / `categorize :into(%h)` write the caller's hash node directly

With `:into(%h)`, the rebuilt buckets are now copied straight into the node of
the hash the call was given (`container_rebuild_in_place`). Every holder of that
hash sees them: the caller's slot, a closure over it, a `:=` alias, a hash
parameter's caller. The binder used to look the caller's variable up by name
(`into=var` from the call's argument sources, or an env search by identity) and
store there.

This is ADR-19693 stage 5's second builtin site. A gdb probe of the by-name
store shows no hits for mainline, closure-captured, method-local, aliased,
loop-local and parameter targets
(`t/collections/hash/hash-classify-into-writes-caller-node.t`). A target that is
not a plain Hash, which needs a real rebinding, still goes by name.
