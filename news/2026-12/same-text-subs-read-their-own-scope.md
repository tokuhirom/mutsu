# A sub that repeats the text of an outer one reads its own block

```raku
my $v = 1;
sub plus { $v + 1 }
{
    my $v = 5;
    sub plus { $v + 1 }
    say plus;   # 6, was 2
}
say plus;       # 2
```

The inner declaration was taken for the outer one, because the two read alike.
The same went for a constant, a sub, a class or an operator that the block
declares and both subs name.

A sub declared in an anonymous `sub` or `method`, or in a sub that also declares
a `subset`, no longer replaces the outer one of that name after the call. A
closure returned from an anonymous sub still finds the variables that a sub
beside it reads:

```raku
sub maker($v) { sub { sub inner { $v }; -> { inner } } }
say maker(3)()();   # 3, was (Any)
```

A sub kept after its block reads the variables of that block, also when another
block declares a sub of the same name.
