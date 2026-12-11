use Test;

# A side of a list smartmatch that `.is-lazy` never matches and is never
# read, so an infinite one does not hang. An identical lazy Array still
# matches itself; a lazy Seq does not. Expected values are rakudo
# 2026.11's (#21065).

plan 11;

nok (lazy gather { take 1; take 2 }) ~~ (1, 2), 'lazy gather on the left';
nok (1, 2) ~~ (lazy gather { take 1; take 2 }), 'lazy gather on the right';
nok (lazy gather { loop { take 1 } }) ~~ (1, 2), 'an infinite lazy gather is not read';
my $inf = lazy gather { loop { take 1 } };
nok $inf ~~ (1, 2), 'an infinite lazy gather in a variable is not read';
nok (lazy 1, 2) ~~ (1, 2), 'lazy list';
nok (1..3).lazy ~~ (1, 2, 3), '.lazy over a finite range';

my $q = (1..*).map(* + 1);
nok $q ~~ $q, 'a lazy Seq does not match itself';
my @a = lazy 1, 2;
ok @a ~~ @a, 'an identical lazy Array matches itself';

ok (gather { take 1; take 2 }) ~~ (1, 2), 'a plain gather is still compared';
ok (1, 2) ~~ (gather { take 1; take 2 }), 'a plain gather on the right is still compared';
ok (1, 2).map(* + 0) ~~ (1, 2), 'a finite map is still compared';
