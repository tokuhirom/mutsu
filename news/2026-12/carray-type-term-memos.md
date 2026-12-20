# Cheaper `C[T]` terms and CArray type checks

Three per-call costs in NativeCall-heavy code (Find-clusters'
`euclidean-distance`, #21074) are gone:

- `CArray[num64]` evaluated as a term (`CArray[num64].new`) answers from the
  parameterization memo at the start of the `Index` op, before the general
  subscript preamble (1.26 -> 1.00 us per `CArray[num64].new`).
- A built-in list matched against a registered class (`@a ~~ CArray[num64]`)
  and a `CArray[T].new` instance matched against its own `CArray[T]`
  remember the verdict for the type object judged last, per registry
  declaration generation.
- `.elems` on a managed `CArray` reads the buffer length directly instead of
  looking up and dispatching the `nqp::elems` op.

`Math::DistanceFunctions::Native::euclidean-distance` on two CArrays: 11.1 ->
9.6 us per call.
