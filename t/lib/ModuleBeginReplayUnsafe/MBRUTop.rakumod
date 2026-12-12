unit module MBRUTop;
my %h;
BEGIN { note "MBRUTop begin"; %h<k> = "v".uc }
my $x;
BEGIN { note "MBRUTop begin2"; $x = 5 }
sub mbru-top is export { %h<k> ~ $x }
