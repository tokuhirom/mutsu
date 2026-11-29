# A JIT method site with a kernel plan calls the kernel from native code

ADR-19537's first JIT specialization (S2/S3) is in (`src/vm/vm_jit_site_arm.rs`).

Before, a `CallMethod`/`CallMethodMut` site in JIT code always called the generic helper. That helper re-entered `exec_call_method_mut_site`, which then:

- decoded the site's shape;
- armed it for recording;
- hashed `(chunk, ip, class)` into the site table and cloned the entry;
- only then reached the kernel lane.

Now, when a chunk is compiled, each method site whose site-cache entries all answer with a planned call that carries a method kernel gets an *arm*. An arm is a leaked, immutable snapshot of those entries, for at most four receiver classes. The emitted code passes the arm to `call_method_arm`. It replays an entry only under the site cache's own guards:

- the receiver's class;
- the process-wide gates;
- no wrap of the method;
- both registry generations.

It replays through the cache's own kernel lane. Anything else runs the generic path from the unchanged stack, so a stale arm is never wrong, only slower; no code is patched and nothing is deoptimized. `MUTSU_JIT_SPEC=off` turns arms off.

Callgrind, profiling build, `BENCH_DET=1`, the same binary with `MUTSU_JIT_SPEC=off` vs on:

| benchmark | off | on |
| --- | ---: | ---: |
| `bench-class` | 202.5M Ir | 198.1M Ir (-2.2%) |
| `method-call` | 135.2M Ir | 131.8M Ir (-2.5%) |
| `poly-call` | 150.7M Ir | 150.2M Ir (-0.3%) |
