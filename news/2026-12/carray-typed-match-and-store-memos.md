# Cheaper `~~ CArray[num64]` and typed CArray stores

Three per-execution costs on Anton's Find-clusters path are now paid once.

- `$v ~~ CArray[num64]` answers from the type the first evaluation of that
  parameterization built. Both names are bare type names, so the match is a
  type test, as it is in rakudo, which resolves such a typename at compile
  time; the right side no longer runs as a nested range each time.
- A typed `CArray` store or read remembers which typed role the class takes
  its `ASSIGN-POS`/`AT-POS` from, until the class registry changes.
- An operator site inside a scope that imports user candidates for a
  built-in operator (NativeCall's `postcircumfix:<[ ]>`) remembers the
  dispatcher it found, until the lexical import sets change.
