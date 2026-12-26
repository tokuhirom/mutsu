use Test;

# A built-in method that takes a number counts the elements of a list it is given.

plan 35;

my @s = 1, 2;
my $range = 1..2;

is "abcdef".substr(@s), 'cdef', '.substr from an Array';
is "abcdef".substr(0, @s), 'ab', '.substr so many as an Array has';
is "abcdef".substr(0, { a => 1, b => 2 }), 'ab', '... as a Hash has';
is "abcdef".substr(0, set(1, 2)), 'ab', '... as a Set has';
is "abcdef".substr(0, 1..2), 'ab', '... as a Range has';
is "abcdef".substr(0, $range), 'ab', '... as a Range in a variable has';
is "abcdef".substr(1..2), 'bc', 'but a Range alone is the part to take';
is "abcdef".substr($range), 'bc', '... also from a variable';

is 10.base(@s), '1010', '.base with an Array';
is 10.base($range), '1010', '.base with a Range';
is 7.3.round(@s), 8, 'Rat.round with an Array';
is 7.round($range), 8, 'Int.round with a Range';
is-deeply (1..9).head(@s).List, (1, 2), 'Range.head with an Array';
is-deeply (1..9).List.head((4, 5, 6)).List, (1, 2, 3), 'List.head with a List';
is-deeply (1..9).List.head($range).List, (1, 2), 'List.head with a Range';
is-deeply (1..5).skip(@s).List, (3, 4, 5), '.skip with an Array';
is-deeply (1..5).List.skip($range).List, (3, 4, 5), '.skip with a Range';
is-deeply (1..5).List.rotate(@s).List, (3, 4, 5, 1, 2), '.rotate with an Array';
is (1..9).List.pick(@s).elems, 2, '.pick with an Array';
is (1..9).roll($range).elems, 2, '.roll with a Range';
is "ab".indent(@s), '  ab', '.indent with an Array';
is "abcd".chop(@s), 'ab', '.chop with an Array';
is-deeply (1..3).List.combinations(@s).List, ((1, 2), (1, 3), (2, 3)), '.combinations with an Array';
is (1..3).List.combinations(1..2).elems, 6, 'but a Range gives the sizes to take';

is "abcdef".substr(@s.grep(* > 1)), 'bcdef', '.substr with a .grep not read yet';
is "abcdef".substr(0, @s.map({ $_ })), 'ab', '.substr with a .map not read yet';
is 10.base(@s.map({ $_ })), '1010', '.base with a .map';
is 7.3.round(@s.map({ $_ })), 8, '.round with a .map';
is-deeply (1..9).List.head(@s.grep(* > 1)).List, (1,), '.head with a .grep';
is-deeply (1..9).head(gather { take 1; take 2 }).List, (1, 2), '.head with a gather';

is substr("abcdef", @s), 'cdef', 'the sub substr with an Array';
is substr("abcdef", 0, @s.map({ $_ })), 'ab', 'the sub substr with a .map';
is-deeply head(@s, 1..9).List, (1, 2), 'the sub head with an Array';
is "abcdef".substr(0, "a" .. "c"), 'abc', '.substr with a Range of strings';
is-deeply (1..9).head("a" .. "c").List, (1, 2, 3), '.head with a Range of strings';
