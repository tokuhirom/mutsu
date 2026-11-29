# A cheaper Cranelift tier for large JIT chunks

The JIT compiled every chunk with `opt_level=speed` and the backtracking
register allocator, at ~120k instructions per bytecode op (#19631). A large
chunk is almost all helper-shim calls, which the optimizer cannot improve, so
the cost bought nothing: JSON::Fast's 267-op `jsonify` body took ~36M
instructions to compile, more than a run of `bench-json-fast-encode` gets back.

`src/vm/vm_jit_engine.rs` now holds two engines. A range of 128 ops or more
(`MUTSU_JIT_FAST_TIER_OPS` tunes the cut) compiles in the fast tier:
`opt_level=none` with the single-pass register allocator. There, a run of
straight-line ops with no jump target inside it is one `step_run` call
(`src/vm/vm_jit_step_run.rs`) that dispatches the ops in a loop, instead of one
call, status branch and error block per op. Kernels and smaller chunks (the
bench suite's p90 is 27 ops) keep the speed tier.

With #19632's `with`/`given` coverage applied, on `bench-json-fast-encode`
(callgrind, release, one binary, the tier switched by the variable) compiling
the body went from 36.5M to 19.5M instructions and the `BENCH_DET=1` total from
395.3M to 376.9M (−4.7%). One warm workload costs 315.3M against 312.8M
(+0.8%), the price of unoptimized code. The whole `t/` suite passes with every
chunk forced into the fast tier.
