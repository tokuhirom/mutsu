use Test;

# What the list routines make of a value in a `$` container, and of a
# Slip among their arguments (ADR-23782).

plan 28;

my $l = (3, 1, 2);
my $a = [3, 1, 2];
my $h = { a => 1 };

# Eigenstates are values without a container.
is any($a, 9).raku, 'any([3, 1, 2], 9)', 'any';
is all($l, 9).raku, 'all((3, 1, 2), 9)', 'all';
is ($a | 9).raku, 'any([3, 1, 2], 9)', 'infix:<|>';
is ([&] $a, 9).raku, 'all([3, 1, 2], 9)', '[&]';
is any(%(a => 1)).raku, 'any(:a(1))', 'a bare Hash gives its pairs';

# `cache(+@l)` answers an Array, and a List over a Seq.
is cache(3, 1).raku, '[3, 1]', 'cache of several values';
is cache($l).raku, '[(3, 1, 2),]', 'cache of a List in a variable';
is cache((3, 1).map({ $_ })).raku, '(3, 1)', 'cache of a Seq';
is cache((1..*).map({ $_ }))[^2].List, (1, 2), 'cache of an endless Seq';

# `max` and `min` answer one item.
is min((3, 1), 9).raku, '$(3, 1)', 'min of a List and a number';
is max((1, 2), (3, 4)).raku, '$(3, 4)', 'max of two Lists';
is min([(1, 2), (3, 4)]).raku, '$(1, 2)', 'min of an Array of Lists';
is max((3, 1), 9).raku, '9', 'a number stays as it is';

is reverse((3, 1), 9).raku, '(9, $(3, 1)).Seq', 'reverse of several values';
is reverse(((3, 1), 9)).raku, '(9, (3, 1)).Seq', 'reverse of one List';
is reverse(%(a => 1)).raku, '(:a(1),).Seq', 'reverse of a Hash';

# A Slip gives its elements as arguments.
is zip(slip((1, 2), (3, 4))).raku, '((1, 3), (2, 4)).Seq', 'zip';
is cross(slip((1,), (3, 4))).raku, '((1, 3), (1, 4)).Seq', 'cross';
is set(slip(3, 1)).elems, 2, 'set';
is bag(slip(3, 3), 1).total, 3, 'bag';
is sum(slip(3, 1, 2)), 6, 'sum';

# `val` reads each of its arguments.
is-deeply val('3', 'x').List, (IntStr.new(3, '3'), 'x'), 'val of several strings';
is-deeply val(('3', ('4', 'x'))).List, (IntStr.new(3, '3'), IntStr.new(4, '4'), 'x'), 'val of a List';
is-deeply val(['5']).List, (IntStr.new(5, '5'),), 'val of an Array';
is-deeply val('3'), IntStr.new(3, '3'), 'val of one string';
is val($h).^name, 'Hash', 'val of a Hash is the Hash';

# The pair of a Set holds the value, not its container.
is set($a).pairs[0].key.raku, '[3, 1, 2]', 'key of a Set pair';
ok set($a){$a}, 'and the Array is found in the Set';
