# A `BEGIN` or computed constant in a class body leaves the file's variables alone

The types declared ahead of a class with a `BEGIN` that names a variable kept
another variable from then on:

```raku
my $z = 200;
class A { method m { $z++ } }
class B { BEGIN { $z } }
say A.m;    # 200, was 0
say $z;     # 201, was 200
```

What the `BEGIN` left, `$z` bound to the container it used, replaced the
variable after the methods of `A` had captured it. The binding is now seen by
the code that declares `$z`, so the captures follow it (#25999).

A variable also lost its value when a class or module computed something from
it at compile time, and so did a variable of a block in such a body:

```raku
my $z = 200;
class B { constant k = $z.defined }
say $z;     # 200, was (Any)

class C { { my $y = 2; BEGIN $y.defined; say $y } }    # 2, was (Any)
```

The binding ran at the declaration's place, after the assignment. It now runs
ahead of the program's statements, as it did outside a type's body.
