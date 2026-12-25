use v6;
use Test;

plan 8;

# `[&f]` is an additive operator that groups to the left.
sub f($a, $b) { "($a $b)" }
is 2 * 3 [&f] 4 * 5, '(6 20)', '[&f] is looser than *';
is 1 [&f] 2 [&f] 3, '((1 2) 3)', '[&f] groups to the left';
is 1 [&f] 2 ~ 3, '(1 2)3', '[&f] is tighter than ~';
is 1 R[&f] 2, '(2 1)', 'R[&f] swaps';
is 1 R[&f] 2 R[&f] 3, '((3 2) 1)', 'R[&f] groups to the right';
my $x = 1;
$x [&f]= 5;
is $x, '(1 5)', '$x [&f]= 5 assigns';
sub g($a, $b, :$x = 0) { "$a-$b-$x" }
is (1 [&g] 2 :x(3)), '1-2-3', 'an adverb of [&g]';
is 9 [&infix:<->] 4 [&infix:<->] 3, 2, '[&infix:<->] twice';
