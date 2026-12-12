unit module MBRUValueUnsafe;
my $safe = BEGIN { note "MBRUValueUnsafe begin-safe"; 3 };
my @unsafe = BEGIN do { note "MBRUValueUnsafe begin-unsafe"; (^3)>>.fmt("%02x") };
BEGIN { note "MBRUValueUnsafe begin-after" }
sub mbru-value-unsafe is export { "$safe @unsafe[]" }
