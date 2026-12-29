# `sort` tells a list of nothing but Ints, or of nothing but Strs, apart once.
# Lists that only look like one keep the general `cmp` order.
use Test;

plan 24;

my @i = 10, -3, 7, 0, 7, 2;
is @i.sort.join(' '), '-3 0 2 7 7 10', 'Ints in an array';
is sort(@i).join(' '), '-3 0 2 7 7 10', 'the same through the sub';
is (10, 9, 100).sort.join(' '), '9 10 100', 'Ints in a List';
is @i.join(' '), '10 -3 7 0 7 2', 'the array keeps its own order';
is (3, 10 ** 30, -(10 ** 30), 4).sort.join(' '), "-{10 ** 30} 3 4 {10 ** 30}", 'an Int past 64 bits';

my @s = <pear apple fig Apple>, 'é', 'z', '';
@s = @s.map(*.Slip);
is @s.sort.join('|'), '|Apple|apple|fig|pear|z|é', 'Strs by codepoint';
is sort(@s).join('|'), '|Apple|apple|fig|pear|z|é', 'the same through the sub';
is ('10', '9', '1').sort.join(' '), '1 10 9', 'strings of digits are strings';
is <10 9 1>.sort.join(' '), '1 9 10', 'allomorphs are numbers';

is (2, '10', 1).sort.join(' '), '1 10 2', 'an Int beside a Str';
is (3, 2.5, 1e0).sort.join(' '), '1 2.5 3', 'an Int beside a Rat and a Num';
is (True, 0, 2).sort.join(' '), '0 True 2', 'an Int beside a Bool';
is (3, -Inf, Inf, 1).sort.join(' '), '-Inf 1 3 Inf', 'an Int beside the infinities';

my $x = 5;
my @bound = 9, 1;
@bound[2] := $x;
is @bound.sort.join(' '), '1 5 9', 'an element bound to a variable';
my $sorted = @i.sort;
is $sorted.join(' '), '-3 0 2 7 7 10', 'a kept sort';
is @i.sort.join(' '), '-3 0 2 7 7 10', 'and another one after it';

is ().sort.elems, 0, 'nothing';
is (4,).sort.join(' '), '4', 'one element';

is <bb a ccc dd e>.sort(*.chars).join(' '), 'a e bb dd ccc', 'equal keys keep their order';
is <bb a ccc dd e>.sort({ -.chars }).join(' '), 'ccc bb dd a e', 'also under a negated key';
is (1, 2, 3, 4, 5).sort(* % 2).join(' '), '2 4 1 3 5', 'keys computed from Ints';
is (1, 2, 3).sort({ $_ == 2 ?? 'a' !! 5 }).join(' '), '1 3 2', 'keys of two kinds';

enum Size <Small Medium Large>;
is (Large, Small, Medium).sort.join(' '), 'Small Medium Large', 'enum values';
is-deeply { b => 1, a => 2 }.sort.map(*.key).List, ('a', 'b'), 'the pairs of a hash';
