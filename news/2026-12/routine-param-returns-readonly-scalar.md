# A routine's plain parameter returns its read-only Scalar

A sub or method whose value is one of its plain `$` parameters, as the bare
tail or as `return $k`, now hands out that parameter's own read-only Scalar,
a fresh one per call, as rakudo does (#17094). Blocks did this already
(#17134).

```raku
sub s($k) { $k }
say s(1).VAR.^name;            # Scalar
for s((1, 2)) { .say }         # (1 2) -- the list stays one item
```

rakudo binds a `$` parameter into that Scalar only when its value could be
an `Iterable`. A parameter typed `Mu`, `Any`, `Cool` or an `Iterable` type
itemizes; any other nominal type binds the value itself, so
`sub t(Int $k) { $k }; t(1).VAR.^name` is `Int`. This rule now applies to
blocks as well, where a typed parameter used to be wrapped too.

TRIR-compiled routines emit the same wrap (`TrOp::ReadonlyParamCell`). A native int kernel
(`fib`, `tak`) keeps running natively. It records in a result bit that its value is a
parameter returned bare, and the Scalar is made only where the kernel hands the result back to
the interpreter (ADR-19288 amendment A2).
A declared return type (`--> Int`) checks the value inside the returned
container.
