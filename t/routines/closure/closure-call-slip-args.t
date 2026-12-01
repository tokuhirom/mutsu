use Test;

# A code value called with a `|slip` argument binds the spread items as
# positionals, whether the call takes the light closure entry or not (#19693).
# Every expected value was checked against rakudo.

plan 8;

my @f = * + * * *, { $^a ~ $^b ~ $^c }, -> $x, $y, $z { $x - $y - $z };
my $A = (10, 2, 3, 4);
is @f[0](|$A[1..3]), 14, 'a WhateverCode';
is @f[1](|$A[1..3]), '234', 'a placeholder block';
is @f[2](|$A[1..3]), -5, 'a pointy block';

my $g = -> $a, $b { "$a/$b" };
is $g(|(1, 2)), '1/2', 'the whole argument list from a slip';
is $g(1, |(2,)), '1/2', 'a positional before the slip';
throws-like { $g(|(1, 2, 3)) }, X::AdHoc, 'too many spread items still fail the arity check';

my $s = -> *@r { @r.elems };
is $s(|(1, 2, 3)), 3, 'a slurpy takes the spread items';

my $sum = 0;
for ^3 -> $i { $sum += @f[$i % 3](|$A[1..3]) }
is $sum, 14 + 234 - 5, 'the same calls in a loop';
