# Cheaper typed CArray stores, `~~ CArray[num64]` and `CArray[num64].new`

Three costs a NativeCall distance module pays on every call (Anton's
Find-clusters benchmark, through Math::DistanceFunctions::Native):

- A typed element store (`$c[$i] = 1e0` into a `CArray[num64]`) at a
  non-negative index of an owned CArray now writes the element storage
  directly instead of dispatching `nqp::bindpos_n` by name. Copying four
  numbers into a fresh CArray went from about 53,500 to 42,500 instructions.
- `CArray[num64]` written at run time looks its type up by the pair of type
  names instead of building a string key, and `$x ~~ CArray[num64]` checks
  the base type first, so an `Array` fails before the role list is built.
  The smartmatch went from about 28,600 to 24,100 instructions.
- `CArray[num64].new` remembers which mixin class each parameterized type
  object creates its instances as, instead of rendering the type's display
  name twice per call. 27,200 to 22,400 instructions.

The euclidean distance of two four-element arrays dropped from 83 to 67 µs.
