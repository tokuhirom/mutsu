# `DYNAMIC::<$x>` finds the variable around the code

A name without `*` is looked up in the scopes around the code that spells it,
as in Rakudo 6.d. mutsu found a variable of a calling routine, read it and
wrote to it:

```raku
sub r { DYNAMIC::<$y> }
my $y = 1;
sub a() { my $y = 5; r() }
say a();    # 1, was 5
```

`DYNAMIC::{$key}`, `$DYNAMIC::y`, `:exists` and stores follow the same rule. A
`$*x` is searched for in the calling frames as before, and so is every name
from 6.e on.

A block run by `.map`, `.grep` or `.first` finds `OUTER::<$x>` (it read `Nil`),
and a store to `LEXICAL::<$x>` dies when no scope has the variable.

`LEXICAL::<$x>` reads a variable the code uses in no other way
(`(1, 2).map({ LEXICAL::<$x> })` gave `Nil`).
