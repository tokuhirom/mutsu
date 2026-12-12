unit module MBISRoutine;
my @l;
sub mbis-routine is export {
    my $z = 5;
    { my $w = 2; BEGIN { note "MBISRoutine begin"; @l = 1, 2, 3 } }
    $z + @l.elems
}
