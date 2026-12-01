# More name tables leave `.data.rel.ro`: NQP ops, method names, Unicode aliases

The second slice of #19798 adds `packed_strs!`, which packs a `[&str; N]`
constant expression into a `PackedStrs` at compile time. A hand-maintained
table can now keep its readable list form. The list is a `const` that only
the compiler reads, so no pointer per entry reaches the binary for the
dynamic loader to relocate at start-up. `keys`, `values` and `seconds` split
`(&str, T)` tables the same way.

Converted:

- `NQP_OPS` (535 op names);
- the Unicode named-sequence and name-alias tables;
- the owner index of the Rakudo method snapshot (`OWNERS`, whose generator
  now writes a `const`);
- the method table's sorted method names and owner names.

Together with the first slice, `.data.rel.ro` is 240 KB smaller than before
(1.62 MB → 1.38 MB). `bench-startup` runs 5.6% fewer instructions, and
`say "hello"` takes ~57 fewer minor page faults.
