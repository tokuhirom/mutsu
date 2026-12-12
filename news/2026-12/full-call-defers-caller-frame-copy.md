# A full call defers its caller-frame copy unless the callee reads its caller

Some code reads its caller's frame by name: `CALLER::<$x>`,
`&CALLER::LEXICAL::(...)`. Upstream `Test`'s `cmp-ok` and `throws-like` do.
Once any such code is loaded, every full call's caller-frame entry copied the
calling frame's slot-only locals into an overlay env. That cost about 2.2k
instructions per call in every program that says `use Test`, whatever the
callee was.

A reader of its immediate caller is always compiled as a `uses_callframe`
chunk. So for any other callee, the entry is only ever a deeper frame to a
reader, which is the reasoning light calls already used
(`push_light_call_caller_frame`). Full calls now do the same:

- They copy eagerly only when the callee reads its caller, or when some code
  reads deeper frames by name (the `DEEP_CALLER_READ_SEEN` /
  `NON_EVAL_REFLECTIVE_SEEN` latches).
- Otherwise they record the frame, and `callframe(N)` makes the copy if it
  ever builds that frame's `.my`.

This is #7565's loop measured with callgrind (slope over 200→1000
iterations, `MUTSU_JIT=off MUTSU_GC=off`, profiling build):

| | Ir / iteration |
| --- | ---: |
| without `use Test` | 44,650 |
| with `use Test`, before | 48,728 (tax 4,091, 9.2%) |
| with `use Test`, after | 46,572 (tax 1,922, 4.3%) |

Most of what remains of the tax is the light call's own caller-frame entry,
which clones the env twice, and `exec_check_read_only_op_gated`.
