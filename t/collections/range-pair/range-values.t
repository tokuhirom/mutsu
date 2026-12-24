use Test;

# Arithmetic on a Range, the list of a string Range, and the sum of a large or
# fractional Range (#23726).

plan 52;

my role Marked { }
my $marked = (2..5) but Marked;
for '+ 5' => $marked + 5, '5 +' => 5 + $marked, '* 2' => $marked * 2, '- 1' => $marked - 1, '/ 2' => $marked / 2 -> $case {
    ok $case.value ~~ Range && $case.value ~~ Marked, "Range $case.key() keeps the role of the Range";
}
is ($marked + 5).min ~ ' ' ~ ($marked + 5).max, '7 10', 'with both ends moved';

is ((1/3..5) * 2).raku, '<2/3>..10', 'a Rat end stays exact';
is ((1..5) * 0.5).raku, '0.5..2.5', 'an Int end times a Rat';
is ((1..5) * 2.0).raku, '2.0..10.0', '... also a whole one';
is ((1..5) * 2e0).raku, '2e0..10e0', 'an Int end times a Num';
is ((10**20 .. 10**21) * 3).raku, '300000000000000000000..3000000000000000000000', 'large ends stay Int';
is ((1..5) * 10**20).raku, '100000000000000000000..500000000000000000000', 'times a large Int';
is ((1..3) * 9223372036854775807).raku, '9223372036854775807..27670116110564327421', 'past 64 bits';
is ((10**20 .. 10**21) / 2).raku, '50000000000000000000.0..500000000000000000000.0', 'large ends halved';
isa-ok (1..5) / 10**20, Range, 'divided by a large Int';
is ((1^..^5) / 2).raku, '0.5^..^2.5', 'excluded ends stay excluded';
is ((2..^5) * 5).raku, '10..^25', 'also in a product';

is ((1..*) + 1).raku, '2..Inf', 'an open end stays open: +';
is ((1..*) - 1).raku, '0..Inf', '... -';
is ((1..*) * 2).raku, '2..Inf', '... *';
is ((1..Inf) / 2).raku, '0.5..Inf', '... /';
is ((1..*) * -1).raku, '-1..-Inf', '... times a negative number';
is ((*..5) + 1).raku, '-Inf..6', 'an open start';
is ((1..*) + 1)[^3].join(' '), '2 3 4', 'and it still counts';

is ('z'..'Y').List.elems, 0, 'no characters downwards';
is ('a'..'Z').List.elems, 0, '... from a small to a capital letter';
is ('b'^..'a').List.elems, 0, '... with an excluded start';
is ('a'..'e').List.join, 'abcde', 'characters upwards';
is ('a'^..^'e').List.join, 'bcd', '... with excluded ends';
is ('aa'..'bb').List.join(' '), 'aa ab ba bb', 'longer strings';
is ('aa'..'B').List.elems, 0, 'a start after the end';
is ('az'..'b').List.join(' '), 'az', 'a longer start before the end';
is ('9'..'10').list.elems, 0, 'digits compare as strings';
is ('09'..'1').list.join(' '), '09', '"09" is before "1"';
is ('10'..'9').list.join(' '), '10', '"10" is before "9"';
is ('1'..'10').list.join(' '), '1', '"2" is after "10"';
is ('1'..'20').list.join(' '), '1 2', '"3" is after "20"';
is ('1'^..'10').list.join(' '), '2', 'the successor of an excluded start is there anyway';
is ('aa'^..'bb').list.join(' '), 'ab bb', 'an excluded start of equal length';
is ('aa'..^'bb').list.join(' '), 'aa ab ba bb', 'the last of an odometer stays';
is ('aa'..^'aa').list.elems, 0, 'an excluded end that is the start';
is (''..'').list.raku, '("",)', 'from an empty string to itself';

is (3.Rat .. (10**100).Rat).sum, (3 .. 10**100).sum, 'the sum of a large range is exact';
is (0.5 ..^ 3.5).sum, 4.5, 'with an excluded end';
is (0.5 ^.. 3.5).sum, 7.5, 'with an excluded start';
is (3.5 .. 9).sum.raku, '36.0', 'a Rat';
is (3.5e0 .. 9).sum.raku, '36e0', 'a Num';
is sum(3.5e0 .. 9).raku, '36e0', 'sum as a sub';
is (5.5 .. 1).sum, 0, 'an empty range';
is (-Inf .. 3).sum, -Inf, 'an open start';

my $seen = '';
for '1'..'20' { $seen ~= $_ }
is $seen, '12', 'a for loop over a string Range';
is ('9'..'10').Seq.elems + ('z'..'Y').Array.elems + [+]('b'..'a'), 0, 'and the other lists';
