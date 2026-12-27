use v6;
use Test;

plan 4;

my @a[2;3] = (1, 2, 3), (4, 5, 6);
is @a[1;**].join(','), '4,5,6', '** in the last dimension';
is @a[1;*].join(','), '4,5,6', 'the same as *';
my @b[2;2;2] = ((1, 2), (3, 4)), ((5, 6), (7, 8));
is @b[1;**].join(','), '5,6,7,8', 'all the dimensions that are left';
throws-like { @a[**;1] }, Exception, message => /'last dimension'/, '** in another dimension';
