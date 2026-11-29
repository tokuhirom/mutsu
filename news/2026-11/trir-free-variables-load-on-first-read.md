# TRIR loads a free variable on its first read

A TRIR routine used to copy every free variable into its frame when the call started, and
release the copies when it returned. JSON::Fast's `str-escape` has five free variables (the
escape tables `$tab`, `$lf`, `$cr`, `$qq` and `$bs`), and reads them only on the branch an escaped
character takes. So almost every call cloned and released five values it never looked at.

A seed that finds the binding cache current now leaves the slots empty (`Option<Value>`, still
one word through the `NanBox` niche) and shares the cached bindings with the frame. The first
read of a slot loads it from those bindings. A reseed after a call leaves an empty slot empty,
and points the frame at re-resolved bindings when the call replaced them. A pop drops empty
slots for free. Safe Rust throughout; no binding is held past its frame (ADR-19510's DESTROY
timing is unchanged).

Together with the reseed identity check (#19666), callgrind on the profiling build with a warm
precompilation cache counts `bench-json-fast-encode` at 344.5M instructions, down from 355.1M
(−3.0%), and `bench-json-fast-decode` at 801.3M, down from 809.2M (−1.0%). `nom-ws` reads its
free variable on every call and is no worse.

Pinned by `t/vm/codegen/adr0110-trir-outer-first-read.t` (#19665).
