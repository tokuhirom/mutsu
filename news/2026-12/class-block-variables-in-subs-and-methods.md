# The variables of a block in a class body

An `our sub` or a method declared in an `if`, a loop or another block of a class
body reads and writes the variables of that block, also when the class, or
another class of the file, has a variable or a sub of the same name:

```raku
class A { my $z = 4; if 1 { my $z = 14; our sub f { $z++; $z } }; our sub g { $z } }
class B { my $z = 4; if 1 { my $z = 24; our sub f { $z } } }
say A::f(), B::f(), A::g();   # 15244
```

`f` answered the variable of its class or that of the other class, and a write
changed the class's own variable or was lost (#25789).
