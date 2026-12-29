# An omitted raw parameter binds the container its default names

The default of an `is raw` (or sigilless) parameter was bound as a value, so a
store to the parameter did not reach the variable the default names:

```raku
my $d = 1;
my @a = 1, 2;
sub f($t is raw = $d)    { $t = 5 }
sub g($t is raw = @a[0]) { $t = 9 }
sub h(\t = $d)           { t = t + 1 }
f(); g(); h();
say $d, @a;     # 6[9 2]; it was 1[1 2]
```

An element, an attribute, an `is rw` accessor, `$_`, an earlier parameter and
either side of `?? !!` work the same way. A default that is a plain value
(`5`, `$d + 1`, a read-only accessor) leaves the parameter read-only, where a
store used to succeed and be lost.
