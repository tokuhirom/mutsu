use v6;
use Test;

# The code of a regex run by a BEGIN calls routines the unit has declared.

plan 3;

sub f() { 'a' }
sub one() { 1 }
my $r;

is BEGIN { ~('a' ~~ /<{ f() }>/) }, 'a', 'an interpolated closure';
is BEGIN { ~('a' ~~ /$(f())/) }, 'a', 'an interpolated expression';
BEGIN 'a' ~~ /a { $r = one() }/;
is $r, 1, 'a code block';
