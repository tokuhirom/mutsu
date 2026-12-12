unit module MBISRequired;
my $x;
our sub mbis-required { { my $local = 0; BEGIN { $x = 'required' } }; $x }
