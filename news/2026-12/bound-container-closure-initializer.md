# A closure in a bound list declaration sees the variables it declares

`my ($a, $b) := (1, { $a })` and `my (Int $a, $b) = 1, { $a }` declare their
variables before the right-hand side runs, as the untyped `=` form did, and so do
the named form (`my (:$a) := …`) and a declaration under a statement modifier.
`our @a := (7, { @a[0] })` rebinds the variable the block captured (#23615).

`$a := @t[0]`, where the element of the `List` is a plain value, binds that value:
a later `$a = 3` dies, as after `my $a := @t[0]`.
