unit class MBRUUnitClassVar;
my @a = 1, 2;
my $c = BEGIN @a;
method value { $c.elems }
