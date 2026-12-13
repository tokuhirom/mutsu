# A bare multi call with no winner skips the uncached proto probe

When a bare-name multi call's dispatch plan picks no winner, mutsu decides
whether to fall back to an arity-only lookup: it does so only when the name has
neither multi candidates nor a proto. The check asked the uncached `has_proto`
(a qualified-name build and a proto-set probe per search package) before the
plan's own `found_multi_candidates` flag, which already settles the common case.

The flag is now checked first, and the proto question goes through the memoized
probe (`proto_resolve_memo`). On the Find-clusters `CArray` store path (#21074)
this drops `run_bare_multi_plan` from 6.8k to 3.5k instructions per store and
`resolve_function_with_types_keyed` from 14.0k to 11.4k.
`t/routines/dispatch/multi-no-winner-proto-fallback.t` pins the refusal on each
side of the decision.
