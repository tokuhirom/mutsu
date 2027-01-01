# `cas($_, …)` in a `for` or a `given` writes the element

```raku
my @a = 3, 4;
for @a { cas($_, 3, 10) }
say @a;                     # [10 4], was [3 4]
```

`atomic-assign($_, …)`, `$_ ⚛= …` and the integer operations reach the element or the
variable as well, and `cas` accepts a sigilless variable (`my \t = my $x; cas(t, 3, 10)`),
which was "Unknown function: cas".

A store through `$_`, a term or a bound variable checks the type of the variable behind it:
`my Str $t = "a"; given $t { $_ ⚛= 5 }` dies. Elements of native arrays other than `int`
refuse the atomic operations, as in Rakudo, and `$_⚛++` refuses an element that holds no integer.
