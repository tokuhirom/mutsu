use Test;

# `Numeric.ACCEPTS` is `==`, also for an integer or a rational too big for a
# native int.

plan 14;

ok 10**30 ~~ 1e30, 'a big Int against a Num';
ok 1e30 ~~ 10**30, 'a Num against a big Int';
nok 10**30 ~~ 1e31, 'a different Num';
ok 10**30 ~~ 10**30, 'two big Ints';
nok 10**30 ~~ 10**30 + 1, 'which compare exactly';
nok 2**70 ~~ 2, 'a small Int';
ok 10**30 ~~ 10**30 + 0i, 'a Complex';
nok 10**30 ~~ 10**30 + 1i, 'a Complex with an imaginary part';
ok 10**30 + 0i ~~ 10**30, 'a Complex on the left';
ok (10**30).FatRat ~~ 10**30, 'a big FatRat';
ok 10**400 ~~ Inf, 'an Int past the range of a Num is Inf, as for ==';
nok 10**30 ~~ NaN, 'NaN';
ok (1e30).ACCEPTS(10**30), '.ACCEPTS';
is (do given 10**30 { when 1e30 { 'yes' }; default { 'no' } }), 'yes', 'when';
