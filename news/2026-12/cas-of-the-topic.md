# `cas($_, …)` in a `for` or a `given` writes the element

```raku
my @a = 3, 4;
for @a { cas($_, 3, 10) }
say @a;                     # [10 4], was [3 4]
```

`atomic-assign($_, …)`, `$_ ⚛= …` and the integer operations reach the element or the
variable as well, and `cas` accepts a sigilless variable (`my \t = my $x; cas(t, 3, 10)`),
which was "Unknown function: cas".
