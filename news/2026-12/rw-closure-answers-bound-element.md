# A closure that answers a bound variable hands out the element

`my $q = 0; $q := @a[0]; my $s = sub () is rw { $q }; $s() = 3` stores into
`@a[0]`. The store replaced the binding of `$q` instead, and the array kept its
old value.
