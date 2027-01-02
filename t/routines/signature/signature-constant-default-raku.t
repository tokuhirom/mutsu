use Test;
use nqp;

# The text of a signature shows the value of a constant that is a default.

plan 5;

constant LOW = -1;
constant NAME = 'ab';
sub f(Int :$y = LOW, Int :$x = LOW) { "$y $x" }
is f(), '-1 -1', 'the defaults';
is &f.signature.raku, ':(Int :$y = -1, Int :$x = -1)', 'the value of a negative constant';
sub g(Str $s = NAME) { $s }
is &g.signature.raku, ':(Str $s = "ab")', 'of a string';
is (LOW + 1, 3 * LOW).raku, '(0, -3)', 'the constant in expressions';

# nqp::decont of an item answers the list itself.
my $l = [1, 2];
my @a = nqp::decont($l);
is @a.elems, 2, 'an assigned nqp::decont of an item is its elements';
