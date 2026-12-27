# A parameter typed by an imported `int8` asks the imported type

A module may export a type spelled like a native one, as Native::Overflow does
with its `int8` subset. A variable declared with it was checked already, but a
parameter was still bound as the native type:

```raku
use Own;                       # my subset int8 is export of Int where -128..127
sub f(int8 $a) { say $a }
f(300);                        # 44 before; now a type check failure
```

Subs, methods, pointy blocks, `multi` candidates, `is copy` parameters and code
in an `EVAL` now all use the type the name was imported as (#24752).
