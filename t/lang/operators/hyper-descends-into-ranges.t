use v6;
use Test;

plan 11;

# A Range among the elements of a hyper's operand is descended into.

is-deeply (1..3, 5)>>.Str, (("1", "2", "3"), "5"), 'a Range in a List';

my @a = 1..3, 5..6;
is-deeply @a>>.succ, [(2, 3, 4), (6, 7)], 'Ranges in an Array';
is-deeply @a>>.fmt('%02d'), [("01", "02", "03"), ("05", "06")], '... with an argument';
is-deeply @a>>.&{ $_ * 10 }, [(10, 20, 30), (50, 60)], '... with a block';
is-deeply @a, [1..3, 5..6], 'the Array keeps its Ranges';
is-deeply @a>>.elems, (3, 2), 'a method of the list type is called on the Range';

my @s = 1, 'a'..'c';
is-deeply @s>>.uc, ["1", ("A", "B", "C")], 'a Range of strings';

is-deeply [[1..2,], 7]>>.Str, [[("1", "2"),], "7"], 'a Range two levels down';
is-deeply (-«(1..3, 2)), ((-1, -2, -3), -2), 'a prefix hyper';

my %h = a => 1..3;
is %h>>.Str<a>.join('|'), '1|2|3', 'a Range that a hash holds';

my @r = 1..3, 2;
dies-ok { @r>>++ }, 'the numbers of a Range cannot be stepped';
