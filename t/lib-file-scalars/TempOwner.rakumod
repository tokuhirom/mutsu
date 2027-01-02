# Variables of the same names, which a `temp` restores.
unit module TempOwner;
my $n = 1; my $i = 1000; my $fn = 2; my $fi = 2000;
sub with-temp is export { temp $n = 3; temp $i = 4; temp $fn = 5; temp $fi = 6; $n++; $i++; $fn++; $fi++; bump() }
sub bump is export { $n += 1; $fn += 1; "$n $i $fn $fi" }
