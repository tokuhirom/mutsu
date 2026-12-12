unit module MBRUUnitVar;
my $n = 0;
my $c = BEGIN $n;
BEGIN note "MBRUUnitVar begin-after";
sub mbru-unit-var is export { $c.raku }
