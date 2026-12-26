# A routine reads its own scope's sigilless variable in a file with a `constant`

```raku
my \v = 1;
sub f { v }
{ my \v = 2; say f() }      # 1, was 2
constant c = 1;
```

This holds for a variable that is given a literal or a computed string or
number (#24655).
