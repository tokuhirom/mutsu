use Test;

# `min`, `max` and `minmax` with a junction among the values (#25457).
# rakudo orders with `cmp`, and a junction of orders is neither less nor more.
plan 18;

sub same(Mu $got, Str $expected, Str $what) { is $got.gist, $expected, $what }

same min(1|2, 3), 'any(1, 2)', 'min(1|2, 3)';
same max(1|2, 3), 'any(1, 2)', 'max(1|2, 3)';
same min(1|2, 0), 'any(1, 2)', 'min(1|2, 0)';
same minmax(1|2, 3), 'any(any(1..1, 1..2), any(2..1, 2..2))', 'minmax(1|2, 3)';
same minmax(3, 1|2), '3..3', 'minmax(3, 1|2)';
same minmax(3, 1|2, 5, 0), '0..5', 'minmax(3, 1|2, 5, 0)';
same((1|2, 3).min, 'any(1, 2)', '(1|2, 3).min');
same((1|2, 3).max, 'any(1, 2)', '(1|2, 3).max');
same((1|2, 3).minmax, 'any(any(1..1, 1..2), any(2..1, 2..2))', '(1|2, 3).minmax');
same(([min] 1|2, 3), 'any(1, 2)', '([min] 1|2, 3)');
same(([max] 3, 1|5, 4), '4', '([max] 3, 1|5, 4)');
same max(1, 2|5, 3), '3', 'max(1, 2|5, 3)';
same(((1|5) max 3), '3', '((1|5) max 3)');
same((3 max (1|5)), 'any(1, 5)', '(3 max (1|5))');
same(((1|2) min 3), 'any(1, 2)', '((1|2) min 3)');
same min(:by(-*), 1|2, 3), 'any(1, 2)', 'min(:by(-*), 1|2, 3)';
same((3, 1|2, 5).max(:k), '(2)', '(3, 1|2, 5).max(:k)');
same max(1, 2, 3), '3', 'max(1, 2, 3)';
