### An `EVAL` in a class body finds the variables around the class

```raku
my @s = 5;
class B { my $z = 3; EVAL q[@s.push($z)] }
say @s;      # [5 3], was [5]
```

The same holds in role and module bodies (#23727).
