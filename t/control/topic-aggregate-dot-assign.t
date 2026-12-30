use Test;

# `.=` on a topic that is an Array or a Hash itself is a list assignment to it.

plan 6;

my @a = 1, 2, 3;
given @a { .=map(* + 1) }
is-deeply @a, [2, 3, 4], 'given @a { .=map }';

my @b = 3, 4;
for @a, @b { .=reverse }
is-deeply (@a, @b), ([4, 3, 2], [4, 3]), 'for @a, @b { .=reverse }';

my $s = [1, 2];
for $s { .=map(* * 2) }
is-deeply $s, (2, 4).Seq, 'a Scalar is assigned as a Scalar';

my @c = 1, 2;
dies-ok { for $@c { .=map(* + 1) } }, 'an itemized Array is a value, not a container';

my @shaped[3] = 1, 2, 3;
given @shaped { .=map(* + 1) }
is-deeply @shaped.shape, (3,), 'a shaped array keeps its shape';
is @shaped.join(','), '2,3,4', '... and takes the items';
