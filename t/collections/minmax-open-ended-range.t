use Test;

# The open end of a Range is an infinity for `minmax` too.

plan 8;

is-deeply ((2..Inf) minmax (3..4)), 2..Inf, 'a range up to Inf';
is-deeply ((-Inf..2) minmax (3..4)), -Inf..4, 'a range from -Inf';
is-deeply ((1..*) minmax (3..4)), 1..Inf, 'a range up to *';
is-deeply ((1^..^*) minmax (3..4)), 1^..^Inf, 'a range with excluded ends';
is-deeply ((1..Inf) minmax 5), 1..Inf, 'a range and a number';
is-deeply ((2..Inf), (1..2)).minmax, 1..Inf, '.minmax of ranges';
is-deeply ([minmax] (1..Inf), (0..2)), 0..Inf, '[minmax] of ranges';
is-deeply ((^Inf) minmax (1..2)), 0..^Inf, 'the upto operator';
