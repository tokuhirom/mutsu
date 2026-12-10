# A return-type check FETCHes a returned Proxy once

A sub or method with a `--> Type` whose body ended in a `Proxy` FETCHed it
twice. The return-type check FETCHed it to look at the value, and the caller
FETCHed the Proxy it still got back. A routine that returns no container now
FETCHes the Proxy once, before the check, and hands that value to the caller,
as rakudo does. An `is rw` / `is raw` routine still hands back the Proxy, so a
write reaches its STORE (#20782).
