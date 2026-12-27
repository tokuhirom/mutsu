# A number matched against a junction of numbers, `$x ~~ Inf | -Inf`.
use Test;

plan 16;

sub inf($x) { $x ~~ Inf | -Inf }
is-deeply inf(0.5e0), False, 'finite';
is-deeply inf(Inf), True, 'Inf';
is-deeply inf(-Inf), True, '-Inf';
is-deeply inf(NaN), False, 'NaN is no Inf';
is-deeply inf(3), False, 'an Int';
is-deeply inf(1/2), False, 'a Rat';
is-deeply inf('Inf'), True, 'a numeric string';
is-deeply inf(Num), False, 'a type object';
is-deeply (NaN ~~ NaN | 1e0), True, 'NaN matches NaN';
is-deeply (0e0 ~~ -0e0 | 1e0), True, 'negative zero';
is-deeply (2 ~~ 1 | 2), True, 'Ints';
is-deeply (2 ~~ 1 & 2), False, 'all';
is-deeply (2 ~~ none(1, 3)), True, 'none';
is-deeply (2 ~~ one(2, 2)), False, 'one, matched twice';
is-deeply (2 !~~ 1 | 2), False, 'negated';
is-deeply (2 ~~ 2e0 | 3), True, 'an Int and a Num';
