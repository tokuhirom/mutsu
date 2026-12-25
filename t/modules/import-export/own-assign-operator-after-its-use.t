use Test;

# A user's `infix:<+=>` next to uses of `+=` that it does not match, or that
# come before it, once compiled into itself without end.

plan 3;

class Counter { has $.n = 0 }

my $before = 3;
$before += 4;
is $before, 7, '`+=` above the declaration of an own `+=`';

multi infix:<+=>(Counter $a, UInt() $b) { "own $b" }

is (Counter.new += 5), 'own 5', 'the own operator';

is-deeply [1, 2].map({ my $x = Counter; $x += $_ }).List, ('own 1', 'own 2'),
    '... in the block of a `.map`';
