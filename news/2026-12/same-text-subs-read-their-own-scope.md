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
