# An `@`/`%` argument binds the caller's own node, with no exit writeback

ADR-19693 stage 4 begins with `@`/`%` sharing. A plain `@q`/`%p` parameter,
and a `$n` (positional or named) parameter handed an `@`/`%` variable, already
held the caller's Array/Hash node. The binder still queued a by-name
writeback for each of them, and the `$` forms boxed the node in a fresh
shared cell first. Every mutation in the callee lands in that one node: a
whole-aggregate `@q = ...` is SetLocal's in-place `Array.STORE`/`Hash.STORE`,
and a `$` parameter cannot be assigned at all. So none of those writebacks
did anything. The binder now checks, after the bind, whether the parameter
holds the caller's node, and queues the writeback only when the value was
coerced or copied.

One copy was hiding there. Binding an object hash (`my %o{Mu}`) to a `%`
parameter re-tagged it with the canonical `Hash[Any,Mu]` declared type. The
declaration had left that type unset, so the two looked different, and
copy-on-write gave the parameter a copy of the hash. Stores through the
parameter reached the caller only through the name writeback, and
`%h.WHICH` inside the callee differed from the caller's. The re-tag now
treats the two spellings as the same type, so the parameter is the caller's
hash, as in rakudo.

Measured with a gdb breakpoint on `apply_rw_bindings_to_env`, the calls with
a non-empty writeback list dropped from 45 to 1 in `param-array-alias.t`, from
36 to 0 in `aggregate-param-shares-container.t` and from 37 to 0 in
`named-param-container-share.t`. Pinned by
`t/routines/signature/aggregate-param-binds-caller-node.t`.
