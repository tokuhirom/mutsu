# The JIT runs `with`/`given` bodies and `do` blocks

A chunk holding any compound op used to be rejected by the JIT as a whole, so a
routine whose body is a `with obj { ... }` never ran natively — JSON::Fast's
`jsonify`, called for every value `to-json` writes, among them. Its body did not
run natively either: `exec_given_op` stepped through it op by op, re-reading the
`when_matched` flag after each one.

Now `Given` and `DoBlockExpr` are compound JIT steps: one shim runs the op, body
included, and the native code resumes at the op's static `body_end`
(`src/vm/vm_jit_compound_step.rs`, which checks that contract). The compiler
marks a `given` body with no `when`/`default`/`try`/succeed barrier as
`body_ranged`, and such a body runs through `run_range`, so a hot one becomes a
JIT range of its own. `CallDefined` (the `with` test) and `GetLocalRaw` joined
the straight-line step list.

On `bench-json-fast-encode` (callgrind, release builds) one warm workload went
from 338.0M to 326.5M instructions (−3.4%), and the interpreter dispatches per
run fell from 309k to 225k. The `BENCH_DET=1` total rose from 385.1M to 406.8M:
it runs the workload once, and Cranelift spends ~32M compiling the 267-op body,
mostly in register allocation and the egraph pass.
