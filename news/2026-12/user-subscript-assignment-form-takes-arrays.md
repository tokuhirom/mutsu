# A user `postcircumfix:<[ ]>` that takes the assigned value is called for arrays

```raku
multi sub postcircumfix:<[ ]>(@t, Int:D $i, $v) { @t.ASSIGN-POS($i, $v + 100) }
my @a;
@a[0] = 1;
say @a;      # [101]    was: [1]
```

Only a store into an object asked such a candidate (#23903). Now a store into an array or a hash
does as well: a variable, an attribute, an element of an element (`@a[0][1] = 2`) and a computed
target (`f()[0] = 1`). `@a[0] += 1`, `@a[0]++` and `(@a[0], @a[1]) = 1, 2` assign to the element's
container and do not ask it, as in Rakudo.

`@a.ASSIGN-POS($i, $v)` stores into the container of an element that a variable is bound to
(`my $r := @a[0]`). It replaced the element, and `$r` kept the old value.
