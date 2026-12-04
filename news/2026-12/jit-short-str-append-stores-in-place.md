# A JIT loop's short `~=` literal is one store into the held buffer

A JIT-compiled loop that appends a short literal, such as `$s ~= 'x'`, calls
`kernel_str_append_short` once per iteration. That helper saved five registers
on every call, because its rare paths needed them. It also called `memcpy` for
literals longer than one byte.

Its fast path now applies when the loop already holds the buffer and the buffer
has 8 bytes of spare capacity. It stores the literal's packed 8-byte word in one
unaligned write and moves the length by the literal's size. Taking the buffer
and growing it moved to a cold sibling function, which the fast path tail-jumps
to. The fast path no longer saves any register or calls `memcpy`.

On `benchmarks/string-concat.raku` (JIT on):

- Instructions: 18.03M → 15.32M (−15.0%); the kernel itself −48.7%.
- Timed section, paired runs: −15% to −19%.
- Whole-process wall, three rounds of 40 paired runs with non-incremental release
  builds: −2.1%, −4.0% and −3.0%. Startup (`-e ''`) was unchanged.
