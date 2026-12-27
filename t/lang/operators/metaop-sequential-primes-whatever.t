use v6;
use Test;

# A `*` beside an infix under the `S` metaoperator primes, also where the
# plain infix takes the `*` as a value.

plan 11;

is (1 Sxx *)(2), (1, 1), '1 Sxx *';
is (* Sxx 2)(5), (5, 5), '* Sxx 2';
is (* Sxx *)(5, 2), (5, 5), '* Sxx *';
is (1 S.. *)(3), 1..3, '1 S.. *';
is (1 S... *)(3), (1, 2, 3), '1 S... *';
ok (5 S~~ *)(5), '5 S~~ *';
isa-ok (5 S~~ *), WhateverCode, '5 S~~ * is a WhateverCode';
ok (5 S~~ *.succ)(4), '5 S~~ *.succ';
ok (5 S!~~ *.succ)(41), '5 S!~~ *.succ';
ok (* S!~~ 5)(41), '* S!~~ 5';
isa-ok (1 xx *), Seq, 'the plain xx still takes the *';
