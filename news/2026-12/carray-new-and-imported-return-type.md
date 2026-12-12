# Cheaper `CArray[...].new` and imported-type return checks

Two per-call costs on the NativeCall path that `copy-to-carray` (and so the
`ML::Clustering` benchmark's native distance functions) paid on every call:

- Deciding whether a built-in candidate of a method outranks the program's own
  `multi` (#12751) materialized one synthetic `MethodDef` per built-in
  candidate before looking at the program's side, which answers "no" at once
  for a class the program declares -- NativeCall's `CArray` with its own
  `multi method new` / `ASSIGN-POS`. The program's candidates are now scanned
  first and the built-in ones built only when they can matter.
- Resolving an imported short type name (`CArray` for
  `NativeCall::Types::CArray`), done on each return and parameter check,
  re-probed the term, env and constant-package tables for the qualified target
  after the alias had already reached it. A step onto a package-qualified
  class or role now settles the chain: a qualified name cannot be a `constant`
  alias.

`CArray[num64].new` went from ~57k to ~39k instructions per call; a
module-defined `copy-to-carray(@three-nums, num64)` from 47us to 41us.
