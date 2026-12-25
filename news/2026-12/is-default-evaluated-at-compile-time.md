# `is default(...)` evaluates its argument at compile time

The argument of `is default(...)` is evaluated once, while the declaration is
compiled. A variable that gets its value when the program runs has none yet:

```raku
my $t = 5;
class A { has $.x is default($t) }
say A.new.x;                          # (Any), was 5
my $n = 0;
for ^3 { my $x is default($n++) }
say $n;                               # 0, was 3
```

A `constant`, or a variable a `BEGIN` filled, gives its value as before.

A `BEGIN` block in the initializer of an attribute (`has $.x = BEGIN { ... }`)
no longer dies when it reads a parameter of the routine around the class. What
it writes is there before the first object is made, and it leaves the value of
a variable of the class body alone.
