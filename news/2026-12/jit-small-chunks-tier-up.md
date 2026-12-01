# The JIT compiles a small routine cheaply first and optimizes it once it is hot

A routine body the JIT compiled because it had been called 100 times went
straight to Cranelift's speed tier when it was small (under 128 opcodes). That
tier runs the optimizer and the backtracking register allocator, and it cost
about 4.5M instructions even for a 9-op body. On `bench-ripemd-rounds`, six
small routines took ~27M instructions to compile and earned back only about
half of it, so the benchmark ran slower with the JIT than without (#19693).

Such a body now compiles in the fast tier first (no optimizer, single-pass
register allocation). It compiles again in the speed tier once it has been
called `MUTSU_JIT_UPGRADE_THRESHOLD` times, 10,000 by default, and the entry
pointer then switches to the new code. `MUTSU_JIT_UPGRADE_THRESHOLD=0` restores
the old behaviour. Loop kernels and hot loop ranges are unchanged.

Instructions, same binary, `MUTSU_JIT_UPGRADE_THRESHOLD=0` vs the default:

| row | before | after |
| --- | ---: | ---: |
| fib+jit | 65.8M | 58.5M (-11.2%) |
| bench-tak+jit | 154.6M | 141.8M (-8.3%) |
| bench-fib+jit | 93.6M | 86.3M (-7.8%) |
| debug-guard+jit | 67.6M | 63.6M (-6.0%) |
| bench-ripemd-rounds+jit | 258.9M | 245.8M (-5.1%) |
| bench-multi-dispatch+jit | 1,775.8M | 1,786.7M (+0.6%) |

Every other row moves by less than 1.2%.
