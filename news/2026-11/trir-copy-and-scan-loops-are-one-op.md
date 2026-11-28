# A codepoint copy loop and a whitespace scan run inside one TRIR op

JSON::Fast decodes every string that is not made of word characters alone (a path, a URL, a
`Mod::Name`) in `unjsonify-string`: a per-character `nqp::while` that shifts a codepoint off
a `Uni`, tests it against `\`, tab and newline, and pushes it onto the output. After TRIR's
peephole pass that was six ops per character: the shift, three compare-and-branch tests, the
push and the back edge. On `bench-json-fast-decode` those six were 2.65M of the 7.47M TRIR
ops a run executed, and each paid the switch loop's dispatch.

A last peephole pass (`src/trir/peephole_copy_loop.rs`) now recognizes the loop and replaces
its shift, in place, by `ShiftCopyRun`, which runs the loop inside one op. Each codepoint is
walked through the same tests (they read only the codepoint's slot and only jump forward, so
the walk ends), pushed when they lead to the push, and the loop stops when the source is
empty or a codepoint leaves for the escape or error arm, which then runs op by op as before.
When both lists are `Uni`s and the slot keeps every `u32` as it is, whole runs of up to 64
codepoints are tested first and then appended and shifted off in one step each.

`nom-ws`'s whitespace skip (read the codepoint at a caller's `int $pos is rw`, test it in the
whitespace table, advance, jump back) is the same shape on a smaller scale and becomes one
`ScanAtPosIRef`.

`bench-json-fast-decode` (+jit, callgrind, profiling build, one workload): 1,309,276,598 →
1,196,921,969 instructions (-8.6%), TRIR ops executed 7.47M → 4.5M. Local warm section, 7
alternating runs: 0.197 s → 0.167 s on average (rakudo 0.112-0.124 s on the same box).
`t/vm/codegen/adr0112-trir-copy-loops.t` pins the loops' answers against the untyped path and
rakudo, including escapes, an empty source, a source longer than one batch, a non-`Uni` source
and a sized signed slot.
