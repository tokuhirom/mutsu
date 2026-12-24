use Test;

# Ranges: smartmatching, .Capture and elements past 64 bits.

plan 34;

nok ("a".."c") ~~ (-Inf..Inf), 'strings are inside no numeric range';
nok "a" ~~ (-Inf..Inf), 'nor is one string';
ok "5" ~~ (-Inf..Inf), 'a numeric string is';
ok ("1".."3") ~~ (0..5), 'and a range of them';
nok (NaN..NaN) ~~ (-Inf..Inf), 'NaN is inside nothing';
nok (NaN..NaN) ~~ (NaN..NaN), 'not even NaN';
ok (1..3) ~~ (-Inf..Inf), 'numbers are';
ok (1..^5) ~~ (1..^5), 'the same exclusion';
nok (1..5) ~~ (1..^5), 'an excluded end';
nok (1..5) ~~ (1^..5), 'an excluded start';
ok (1..2) ~~ ("0"..*), 'an open string range';

ok (-10..-12) ~~ 0, 'an empty range has no elements';
nok (3..1) ~~ -1, 'nor fewer';
ok (10^..^10) ~~ 0, 'both ends excluded';
ok ("a".."c") ~~ 3, 'a string range is counted';
ok (2**70 .. 2**70 - 5) ~~ 0, 'big endpoints';

my %h = a => 1;
nok %h ~~ {a => Mu}, 'a hash matches an equal hash, not a pattern';
nok %h ~~ {a => 1.0}, 'the values are compared with eqv';
nok {a => 1} ~~ {a => 1..3}, 'no smartmatch of the values';
ok %h ~~ {a => 1}, 'an equal hash';
ok %(a => {b => 1}) ~~ {a => {b => 1}}, 'nested';

is-deeply (9223372036854775806..Inf)[^4],
    (9223372036854775806, 9223372036854775807, 9223372036854775808, 9223372036854775809), 'slice';
is-deeply (9223372036854775806..*)[3], 9223372036854775809, 'one element';
is-deeply (9223372036854775806..Inf)[1..3],
    (9223372036854775807, 9223372036854775808, 9223372036854775809), 'slice by a range';
is-deeply (9223372036854775806..Inf).head(3).List,
    (9223372036854775806, 9223372036854775807, 9223372036854775808), '.head';
is-deeply (9223372036854775800..9223372036854775807)[7, 8], (9223372036854775807, Nil), 'a closed end';
my @seen;
for 9223372036854775806..Inf { @seen.push: $_; last if @seen == 3 }
is-deeply @seen, [9223372036854775806, 9223372036854775807, 9223372036854775808], 'a loop';

is-deeply (1..5).Capture,
    \(:!excludes-max, :!excludes-min, :!infinite, :is-int, :max(5), :min(1)), '.Capture';
is-deeply (1..Inf).Capture,
    \(:!excludes-max, :!excludes-min, :infinite, :!is-int, :max(Inf), :min(1)), 'to Inf';
is-deeply (1..*).Capture, (1..Inf).Capture, 'to Whatever';
is-deeply (-Inf..5).Capture,
    \(:!excludes-max, :!excludes-min, :infinite, :!is-int, :max(5), :min(-Inf)), 'from -Inf';
is-deeply ("a".."c").Capture,
    \(:!excludes-max, :!excludes-min, :!infinite, :!is-int, :max("c"), :min("a")), 'strings';
ok (NaN..1).infinite, 'a NaN end is no bound';
nok (1..5).infinite, 'a closed range';
