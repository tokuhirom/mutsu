# Key functions of one method call, and Pairs and lists as sort keys

`sort`, `min`, `max`, `classify` and `categorize` ask the method of `*.chars`,
`{ .name }` or `-> $x { $x.value }` directly where the answer is a generated
accessor, a Pair's part or a built-in scalar method, instead of calling a block
for each element. `classify({ $_ })` no longer calls its block.

Pairs are ordered by their keys (`%h.sort`) and lists by their first difference
(`@a.sort({ .name, .age })`) without the steps of the general `cmp` that are
about other kinds of values.

Fixed: `sort` did not check the return type its key function declares, and
`@w.sort(&f.assuming(1))` counted the assumed argument, so that a key function
was called as a comparator and died.
