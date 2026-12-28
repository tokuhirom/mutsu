# Key functions that are one method call

`sort`, `min`, `max`, `classify` and `categorize` ask the method of `*.chars`,
`{ .name }` or `-> $x { $x.value }` directly where the answer is a generated
accessor, a Pair's part or a built-in scalar method, instead of calling a block
for each element.

A sort by several keys (`@a.sort({ .name, .age })`) compares lists that differ
in an integer or a string without the general `cmp`.
