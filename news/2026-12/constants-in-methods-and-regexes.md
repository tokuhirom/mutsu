# Constants and package members mean the ones in scope where they are written

A method of a class declared in a sub, the default of an attribute, a regex and
an enum's value read the constant or the sigilless variable of the scope they
are written in, not one of the block that calls the sub (#24597):

```raku
constant c = 1;
sub f { my class K { method z { c } }; K.z }
{ constant c = 2; say f() }     # 1, was 2
```

So do the types, routines and constants of a `my package P`, named `P::q`. In a
class with an enum of its own, an enum key hides an outer constant of the same
name, as in rakudo.
