# `Pair.value`, `head`/`tail`/`first`, `substr-rw` and `subbuf-rw` assignments are lvalue rows

The lvalue rows of ADR-11276 §9.239 now serve every receiver, not only
instances: the lookup walks the receiver's owners the way the method table's
late rows do. `$pair.value = ...`, `@a.head = ...`, `@a.tail = ...`,
`@a.first(...) = ...`, `$str.substr-rw(...) = ...` and
`$buf.subbuf-rw(...) = ...` moved from by-name arms into rows on `Pair`, `Any`,
`Cool` and `Buf`. Behaviour is unchanged (ADR-11276 §9.240).
