# A parameter typed `SomeClass:D` keeps the fast call path

A sub or `multi` candidate with a parameter typed by a user class or role now
binds on the light call path when the type carries `:D` (`Point:D $p`), as it
already did for the bare name (`Point $p`). The `:D` used to send every call
to the general binder.

- `multi m(A:D $x, Int:D $n)`: 32,000 → 11,800 instructions per call.
- The same beside a value-dependent type (`UInt:D $n`): 46,100 → 13,800.

A plain `sub` whose body runs on the typed register tier was not affected.
