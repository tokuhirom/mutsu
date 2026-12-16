# Three per-call costs that only a file with `use Test` paid

#7565 measures how much slower a hot loop gets when its file loads `Test`.
On 12-13 the tax on its loop was 1,412 instructions per iteration (3.4%);
re-measured on 12-16 it was 2,390 (7.0%). Three costs grew under `use Test`
alone:

- The per-chunk index from a routine name to its declaration plans (#9170)
  hashed the name with the std SipHash. Every by-name call asks it once the
  static-outer latch is set, which `Test` sets, at ~200 instructions a call.
  It now uses an Fx hash of the interned id.
- `lexical_package_for_frame` remembered one answer. A loop that calls a
  named routine and a closure alternates a frame with a file and one without,
  so with a module loaded every other call missed and walked the unit tables
  under their locks. It now keeps the last two answers.
- A closure's return merge (`merge_sigilless_alias_writes`) tested two string
  prefixes on every key of the callee env. The symbol flag word now marks
  those keys, so other keys cost one load.

On #7565's loop (profiling build, `MUTSU_JIT=off MUTSU_GC=off`, callgrind
slope over 200 to 1,000 iterations) the tax went from 2,158 to 1,686
instructions per iteration (6.3% to 4.9%). The goal is 3%, so #7565 stays
open.
