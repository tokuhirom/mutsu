use Test;

# `my @a is List` and `constant @a` over a `Seq.new($iterator)` (#23381).
plan 5;

class It does Iterator {
    has $!n = 0;
    method pull-one { $!n < 3 ?? $!n++ !! IterationEnd }
}
sub it { Seq.new: It.new }
my @a is List = Seq.new(It.new);
is-deeply @a, (0, 1, 2), 'is List';
my @b is List = it;
is @b.elems, 3, 'is List, from a sub';
constant @c = Seq.new(It.new);
is @c.elems, 3, 'constant @c';
is @c[1], 1, 'an element of the constant';
is @c.join(","), "0,1,2", 'read again';
