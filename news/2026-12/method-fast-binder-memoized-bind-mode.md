# Compiled method calls stop re-deriving each parameter's bind mode

Whether binding a `$` parameter keeps, wraps or strips the argument's item
container depends only on the parameter's declaration. Sub calls already read
that answer from a per-routine precompute, but the compiled method fast
binders worked it out again from the declaration on every call. They now read
the method's memoized answer, so the derivation runs once per method.

The sized buffer alias lookup (`buf8` names `Buf[uint8]`) that this
derivation consults also stops copying the type name into a fresh `String`.

`benchmarks/method-call.raku` with the JIT off runs 0.7% fewer instructions
(#20298).
