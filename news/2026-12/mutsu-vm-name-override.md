# `MUTSU_VM_NAME` lets a MoarVM-only build script run

mutsu reports itself as `$*VM.name` `mutsu`, never `moar` (D1 in
`docs/rakudo-divergences.md`). Build scripts that branch on the VM name
therefore refuse to run. LibraryMake's `get-vars` is one: it dies with
"Unknown VM; don't know how to build" for any name but `moar` and `jvm`. That
made Math::DistanceFunctions::Edit, ML::TriesWithFrequencies::Native and
Math::SparseMatrix::Native impossible to install.

The maintainer kept D1 as the default and added an opt-in:
`MUTSU_VM_NAME=moar` makes `$*VM.name` (and `$*VM.config<name>`) report
`moar`. In that mode `$*VM.config` also carries the MoarVM build keys such a
script reads beyond the ones mutsu always reports: `ldusr`, a sprintf pattern
for linking a library by name, and `make`. The precompilation target stays
`mutsu`. With it, all three distributions' builders compile their native
libraries (#20156):

```
MUTSU_VM_NAME=moar mzef install Math::DistanceFunctions::Edit
```
