unit module MBISBlock;
my $x;
{ my $local = 1; BEGIN { note "MBISBlock begin"; $x = 42 } }
sub mbis-block is export { $x }
