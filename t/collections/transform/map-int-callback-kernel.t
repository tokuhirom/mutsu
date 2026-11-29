use Test;

# A `.map` callback whose body is a closed integer expression over its topic
# may run as a native kernel for each plain Int element. Every element the
# kernel cannot finish -- an overflow, a zero divisor, a Str, a Num, a big Int
# -- must still give what the generic body gives.

plan 12;

my @ints;
@ints.push($_) for 1..2000;

is-deeply @ints.map(* * 2)[0, 1999].List, (2, 4000), 'a WhateverCode over an Array';
is-deeply @ints.map({ $_ + 1 })[0, 1999].List, (2, 2001), 'an implicit-topic block';
is-deeply (1..2000).map(* - 1)[0, 1999].List, (0, 1999), 'over a Range';
is [+](@ints.map({ ($_ * 3) div 2 })), 3001000, 'floored div';
is [+](@ints.map({ -$_ mod 7 })), 6005, 'floored mod of negatives';

my @big = @ints.map({ $_ * 4611686018427387904 });
is @big[1], 9223372036854775808, 'an overflow promotes to a big Int';
is @big[0], 4611686018427387904, 'the element before it stayed native';

my @mixed = 1, 2, '3', 4.5, 2**70;
@mixed.push($_) for 5..1000;
is-deeply @mixed.map(* * 2)[^5].List, (2, 4, 6, 9.0, 2**71), 'Str, Rat and big Int elements';

my @with-zero = 1, 2, 0, 4;
@with-zero.push($_) for 5..1000;
my @divided = @with-zero.map({ 12 div $_ });
ok @divided[2] ~~ Failure, 'a zero divisor still yields its Failure';
is @divided[3], 3, 'the next element is divided natively again';

is-deeply @ints.map({ $_ > 1000 ?? 1 !! 0 }).sum, 1000, 'a conditional body';

{
    sub infix:<*>($a, $b) { "custom" }
    is @ints.map(* * 2)[0], 'custom', 'a user infix operator is honoured';
}
