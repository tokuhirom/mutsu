# `MUTSU_JIT_DUMP` shows loop kernels, and their element reads drop a check

`MUTSU_JIT_DUMP` printed the bytecode JIT's ops, CLIF and machine code, but
not a loop kernel's. The loop-kernel compiler now calls the same hooks. For
`mutsu_loop_kernel_<n>` the dump shows the region's ops, the CLIF, the
annotated machine code and the code address.

Reading a kernel's machine code showed that each inline `@a[$i]` read
(#19555) still loaded and compared its view's slot on every iteration. The
entry fills the views in the order of the region's reads, so that check now
happens once per entry instead: `LoopKernelInfo::elem_read_slots` records the
order the kernel was compiled for, and a run whose reads arrive in another
order declines.

Hoisting the views and the range end out of the loop was tried and measured
slower. With a poll call in the loop, only five callee-saved registers
survive it, so the hoisted values were spilled and reloaded. A register-held
safepoint countdown also shifted register allocation in other kernels.
Neither change is kept.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| `benchmarks/bench-threads-serial.raku`, one warm workload (3 runs − 1 run, halved) | 22.29M Ir | 21.68M Ir (-2.7%) |
| `benchmarks/bench-index-read.raku` | 98,484,901 Ir | 97,642,764 Ir |
| `benchmarks/bench-hash.raku` | 53,432,329 Ir | 53,443,841 Ir |
