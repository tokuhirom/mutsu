# A required module does not import its exported protos

Loading a named module with `require` no longer leaves its exported proto
declarations in the caller's `GLOBAL` routine registry. The module retains its
own proto and a later `use` imports it into the requesting scope. A plain
`require Test` can now be followed by a local `proto sub skip` or `subtest`
without a false redeclaration error. The same applies when `require` runs in a
`BEGIN` block. Imports also find the proto when a file's `unit module` name
differs from its filename.
