unit module MBAPClosure;
my $f;
BEGIN { note "MBAPClosure begin"; $f = sub { 7 } }
sub mbap-closure is export { $f() }
