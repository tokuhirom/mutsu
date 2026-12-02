use Test;

# #19993: a slice indexed past its end names no element of the target, so
# assigning to it is X::Assignment::RO on the slice's immutable List, as in
# rakudo, and the target is left unchanged.
plan 5;

my @e = 1, 2, 3;
throws-like { @e[0..1][5] = 7 }, X::Assignment::RO,
    message => 'Cannot modify an immutable List ((1 2))',
    'an Array slice indexed past its end';
is @e, [1, 2, 3], 'leaves the array unchanged';

my $q = 1;
my $n = ($q, 2);
throws-like { $n[0..1][3] = 7 }, X::Assignment::RO, 'so does a List slice';

my %h = a => 1, b => 2;
throws-like { %h<a b>[2] = 5 }, X::Assignment::RO,
    message => 'Cannot modify an immutable List ((1 2))',
    'and a hash slice';

my @f = 1, 2, 3;
@f[0..1][1] = 9;
is @f, [1, 9, 3], 'an index within the slice still stores';
