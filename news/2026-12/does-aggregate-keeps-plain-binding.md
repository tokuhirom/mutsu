# `does` on an Array or Hash no longer rebinds the variable

`%h does R` and `@a does R` compose the role onto the shared Array/Hash node,
and the variable now keeps holding that node instead of being rebound to a
mixin wrapper (ADR-20967 §3.2). The subscript, element-store, `:exists`,
`:delete`, `:=`, `++`, `push`, list-assignment `STORE` and sink paths view the
composed node, so the role's overrides still apply, through the variable and
through any other holder (#21224).

Two bugs went with it. A type check against a plain Hash or Array was
remembered by its kind alone, so after `%q does L`, a check of `%q` could
answer what an unrelated hash had answered before. And `$get().tag`, where a
closure hands back a captured `$v` that holds a composed hash, did not find
the role's method.
