# Closures capture fixed `@`/`%` variables by value

A closure used to read every captured `@` or `%` variable by name, on every
access, unless the variable was already a shared cell. That kept closures
such as `bench-ripemd-rounds`' `reduce -> $A, $j { ... @r[$j] ... }` off the
light closure call, which has no name view to read through (#19693).

An Array or Hash is mutated in place: `push`, an element store and, since
#19758, a whole-container `=` all write into the container itself. So when
nothing can give the NAME a different container after its declaration, the
container is the binding, and a closure may capture it as an upvalue
(ADR-12529 §2.1). The compiler now records those locals
(`CompiledCode::fixed_container_locals`). A name qualifies when it is
declared once and has no other store to its slot: no `=` over the whole
container, no `:=`, no `state`, `temp` or `let`. It must also have no by-name
write or rebind from a nested closure, must never be handed on as a
container, and the chunk must not name lexicals at run time. A whole-container
`=` disqualifies the name because a lazy RHS still rebinds it (#19760). A
lifted `BEGIN` value slot, assigned once by the prologue, is frozen as well.

Together with the call slice (the light closure shape admits name-free
calls), the ripemd lambda now runs light: `run_closure_light` is entered
6,400 times instead of 3,200. `bench-ripemd-rounds` drops from 332.7M to
251.8M instructions (-24.3%), and from 347.7M to 267.0M (-23.2%) with the
JIT.
