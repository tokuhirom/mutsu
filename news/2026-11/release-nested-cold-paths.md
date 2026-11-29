# Releasing a container value keeps its rare paths out of line

`release_nested` (`src/value/nanbox/deep_drop.rs`) bounds the native depth a
dying nested structure can reach (#11217). It runs on every release of a
value kind that may nest -- about 175k times per `bench-json-fast-encode`
workload. Its rare paths sat inline in that function: parking a word at the
depth limit, draining the work list at the outermost release, and the
thread-teardown fallback. Because of them, every release saved and restored
six registers.

Those paths are now `#[cold]` functions of their own. The depth bound, the
park/drain protocol and every guard are unchanged. The function's own cost
drops 8% (callgrind, `bench-json-fast-encode`: 19.5M → 17.9M instructions
over three workloads plus startup). That is about 0.5M instructions per
workload, a small bounded fix rather than progress on a ratio.

A second attempt that read the depth back after the release, instead of
keeping it live across the call, measured worse and was reverted: LLVM then
kept the thread-local address in callee-saved registers instead.
