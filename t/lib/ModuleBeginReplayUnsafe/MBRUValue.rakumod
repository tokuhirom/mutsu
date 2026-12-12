unit module MBRUValue;
my $safe = BEGIN { note "MBRUValue begin-safe"; 3 };
my @unsafe = BEGIN do { note "MBRUValue begin-unsafe"; (^3)>>.fmt("%02x") };
sub mbru-in-sub is export { my $y = BEGIN { note "MBRUValue begin-sub"; 7 }; $y }
BEGIN { note "MBRUValue begin-after" }
sub mbru-value is export { "$safe @unsafe[] {mbru-in-sub}" }
