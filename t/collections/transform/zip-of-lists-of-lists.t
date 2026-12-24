use Test;

# A left operand of Z with two elements, the second a list, is still two
# elements. #23503

plan 9;

my $a = (3, 1);
my $b = (2, 5);

is-deeply (($a, $b) Z(&) ($a, $b)).List, (set(1, 3), set(2, 5)),
    'each list with the one in its place';
is-deeply ($a, $b Z(|) $b, $a).List, (set(1, 2, 3, 5), set(1, 2, 3, 5)),
    'without parentheses too';
is-deeply (((3, 1), (2, 5)) Z(-) ((3,), (5,))).List, (set(1), set(2)), 'with list literals';
is-deeply ((1, (2, 3)) Z+ (10, 20)).List, (11, 22), 'a list counts its elements for Z+';
is-deeply ((1, (2, 3)) Z~ ("a", "b")).List, ("1a", "2 3b"), 'and is joined for Z~';
is-deeply ((1, 2) Z+ (3, 4) Z+ (5, 6)).List, (9, 12), 'three operands';
is-deeply ([Z+] (1, 2), (3, 4), (5, 6)).List, (9, 12), 'a reduction of three';
is-deeply ([Z(|)] ($a, $b), ($b, $a), ((7,), (8,))).List,
    (set(1, 2, 3, 5, 7), set(1, 2, 3, 5, 8)), 'and with a set operator';
is-deeply ($a, $b Z(&) $a, $b Z(&) $a, $b).List, (set(1, 3), set(2, 5)), 'three in a chain';
