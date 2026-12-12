unit package MBRUUnitPackageVar;
my @a = 1, 2;
my $c = BEGIN @a;
BEGIN note "MBRUUnitPackageVar begin-after";
our sub value { $c.elems }
