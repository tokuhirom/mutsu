use v6;
use Test;

plan 6;

my @a[2;3] = (1, 2, 3), (4, 5, 6);
is @a[1;**].join(','), '4,5,6', '** in the last dimension';
is @a[1;*].join(','), '4,5,6', 'the same as *';
my @b[2;2;2] = ((1, 2), (3, 4)), ((5, 6), (7, 8));
is @b[1;**].join(','), '5,6,7,8', 'all the dimensions that are left';
throws-like { @a[**;1] }, Exception, message => /'last dimension'/, '** in another dimension';
my @plain = [1, 2], [3, 4];
throws-like { @plain[1;**] }, X::Multi::NoMatch, 'an array without a shape does not take it';
throws-like { @plain[1;**]:exists }, X::Multi::NoMatch, 'nor with an adverb';
