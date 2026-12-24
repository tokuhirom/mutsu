use Test;

# `$h{...}:delete` with several keys on an object hash in a `$` variable.

plan 6;

my $counts := bag(1, 4, 4).hash;
is-deeply $counts{(4,)}:delete, (2,), 'a slice of one key';
is-deeply $counts.keys.List, (1,), '... removes it';

my $h = :{1 => 'a', 2 => 'b', "2" => 'c', 3 => 'd'};
is-deeply $h{1, 3}:delete, ('a', 'd'), 'a slice of two keys';
is $h.elems, 2, '... removes both';
$h{(2,).Seq}:delete;
is-deeply $h.keys.List, ("2",), 'a Seq of keys tells 2 from "2"';

my @a = :{1 => 2, 3 => 4},;
@a[0]{1, 3}:delete;
is @a[0].elems, 0, 'an object hash in an array element';
