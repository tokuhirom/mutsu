unit module MBAPValue;
my $x;
BEGIN { note "MBAPValue begin"; $x = 42 }
sub mbap-value is export { $x }
