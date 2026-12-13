# Sub calls check their arguments with tag probes

Every cached sub call looks at each argument for a junction (which
autothreads the call) and for the parser's callsite-line marker, and the
binder asks of each one whether it is a raw nqp collection or a BOOT box that
needs hllizing. Both used to decode every argument's full view, and the
hllize question classified a plain `Int` four times. Each is now a probe of
the value's tag, and only a Pair argument is decoded.

`bench-tak` with the JIT off runs 3.1% fewer instructions and `bench-fib` 1.2% fewer (#20099).
