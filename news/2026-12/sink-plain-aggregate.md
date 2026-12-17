# A sunk `@a.push(...)` no longer runs the sink checks on the array

A statement-level `@a.push(...)` (or `.append`, `.unshift`, ...) hands back
the array itself, which was then put through every sink-context check: a
user `sink` method, a Proxy, a lazy list, a Failure. A plain Array or Hash
with no composed role sinks to nothing, so it is now dropped at once. A role
composed onto the aggregate still has its `sink` method run.

Raku++'s `arraypush` kernel: 8% fewer instructions (334 per push).
