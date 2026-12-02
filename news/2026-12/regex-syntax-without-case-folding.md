# Start-up no longer relocates a case-folding table it never reads

mutsu links `regex-syntax` for one job: resolving a `\p{...}` Unicode
property to its codepoint ranges, so a property test is a binary search
(#10439). Its default features also brought in simple case folding, which
only a case-insensitive pattern uses, and mutsu never parses one. That
feature linked a 2,938-row table of `(char, &[char])` pairs. In a
position-independent executable every one of those slices is a pointer the
dynamic loader writes at start-up (#19798).

`regex-syntax` is now built with only the Unicode property features.
`.data.rel.ro` shrinks by 138 KB (1.30 MB to 1.16 MB), with 5,791 fewer
start-up relocations. `benchmarks/bench-startup.raku` runs 3.2% fewer
instructions (2.72M to 2.63M), and `say "hello"` takes about a dozen fewer
minor page faults.
