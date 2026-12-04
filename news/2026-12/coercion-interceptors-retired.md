# The QuantHash, `Map`/`Hash` and `.IO` coercions are answered by their rows

The VM matched `.Set`, `.SetHash`, `.Bag`, `.BagHash`, `.Mix`, `.MixHash`,
`.Map`, `.Hash` and `.IO` by name before the method table, on two call paths.
The rows already answer every shape those checks took, so the checks are gone
(ADR-11276 §9.207). Retiring them exposed and fixed two gaps:

- The per-OS `IO::Path` subclasses (`IO::Path::Unix`, `Win32`, `Cygwin`,
  `QNX`) now inherit `IO::Path` as in rakudo, so `IO::Path::Unix ~~ IO::Path`
  is `True` and `IO::Path::Unix.^mro` is `(Unix) (Path) (Cool) (Any) (Mu)`.
- `Date.IO` and `DateTime.IO` on the type object raise rakudo's
  `X::Parameter::InvalidConcreteness` from the row.
