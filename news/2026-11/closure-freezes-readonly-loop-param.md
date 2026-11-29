# A closure captures a readonly loop parameter by value

`capture_upvalues` freezes a capture into the closure's upvalue array only
when it is a shared cell or a binding nothing can change: a readonly
signature parameter (ADR-12529 §2.1, #15625). Every other capture is read
back by name on each `GetUpvalue`, through the env and the unit-lexical
tables, about 730 instructions per read. `bench-threads`' writers read the
outer loop's `$t` twice per store that way:
`for ^4 -> $t { start { ... @slots[$t * 16 + ...] = $t * 1000 + $i } }`
(#19406).

A readonly `for` parameter is just as fixed for the iteration that creates the
closure. The compiler now records each loop parameter that is not `is rw`,
`is copy`, `is raw` or `<->` and is never `:=`-rebound in the body, and the
finished chunk keeps those whose name no other local shares and that are never
handed on as a container (`WrapVarRef`). `CompiledCode::readonly_loop_params`
holds them, and a closure created in an iteration freezes such a parameter's
value. Unlike `readonly_code_params` the set is per iteration, so nothing that
outlives one relies on it.

`t/routines/signature/closure-captures-loop-param-per-iteration.t` pins
closures from every iteration, `start` blocks, a nested closure, a same-named
variable elsewhere in the code, `is copy` and `is rw` parameters, a parameter
bound to another name, a `start` returning the parameter, a CATCH in the body
and nested loops.
