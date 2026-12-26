# A `my enum` is a type of its own

Two `my enum`s of one name are two types wherever they are declared, and a sub
or a class means the enum, and the keys, of the scope it is written in (#24597):

```raku
my enum E <a b>;
sub f { E.keys.sort ~ E::a.raku ~ E(1) }
{ my enum E <c d>; say f() }    # a bE::ab.
```

A conversion `A(1)` in a sub takes the class `A` of the sub's scope as well.
