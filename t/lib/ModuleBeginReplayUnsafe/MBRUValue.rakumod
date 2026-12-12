unit module MBRUValue;
my $safe = BEGIN { note "MBRUValue begin-safe"; 3 };
my @list = BEGIN { note "MBRUValue begin-list"; ("00", "01") };
sub mbru-in-sub is export { my $y = BEGIN { note "MBRUValue begin-sub"; 7 }; $y }
BEGIN { note "MBRUValue begin-after" }
sub mbru-value is export { "$safe @list[] {mbru-in-sub}" }
