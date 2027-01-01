# A method sees what `:=` binds to an `our` variable

```raku
our $z = 1;
class A { method m { $z } }
my $q = 5;
$z := $q;
say A.m;   # 5
```

`A.m` went on reading the container that `$z` had when the class was declared, as did an attribute default and a block in a method. A `BEGIN` in a later class that mentions `$z` binds it as well, so there the method read an empty variable ([#26025](https://github.com/tokuhirom/mutsu/issues/26025)). The method now holds the variable's binding, as it does for a `my` variable.
