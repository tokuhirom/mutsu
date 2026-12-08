use Test;

plan 5;

# A colonpair right after an infix expression's last term adverbs the
# operator, with or without a space before it (roast
# APPENDICES/A02-some-day-maybe/misc.t).

sub infix:<pl>($a, $b, :$x = 0) { $a + $b + $x }

is (1 pl 2:x(10)), 13, 'no space before the adverb';
is (1 pl 2 :x(10)), 13, 'a space before the adverb';
isa-ok (try ｢*+42:foo｣.EVAL), WhateverCode, 'a WhateverCode with an adverb compiles';
throws-like ｢1+42:foo｣, X::Multi::NoMatch, 'a core operator rejects the unknown adverb';

my %h = a => 1;
ok %h<a>:exists, 'a subscript adverb still binds to the subscript';
