# A return type names the type of the routine's own scope

A sub's `--> A` meant the `my class A` of the block that called it, so a call
from a block with a type of the same name died (#24591, new after v2.0.0):

```raku
my class A { }
sub f(--> A) { A.new }
{ my class A { }; say f() ~~ A }               # False, died before
```

The same holds for `returns A`, `A:D`, a `multi`, a role, and a parameterized
type such as `Array[A]`.
