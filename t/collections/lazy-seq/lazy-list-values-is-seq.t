use Test;

plan 8;

# `List.values` (and so `Array.values`) is a `Seq` of the elements, lazy for a
# lazy list; `Any.values` of a lazy `Seq` is its `List` view (#20136). Each
# answer below is rakudo 2026.11's.

my @a = 1..*;
my $v = @a.values;
is $v.^name, 'Seq', '.values of a lazy Array is a Seq';
ok $v.is-lazy, '... which stays lazy';
is-deeply $v[^3], (1, 2, 3), '... and reads the elements';

my @l = lazy 1, 2;
is @l.values.^name, 'Seq', '.values of a finite lazy Array is a Seq';
is @l.values.gist, '(...)', '... and renders as a lazy Seq';

is (1..*).list.values.^name, 'Seq', '.values of a lazy List is a Seq';
is (1..*).map(* + 1).values.^name, 'List', '.values of a lazy Seq is its List view';
is-deeply (1, 2 ... *).values[^3], (1, 2, 3), '... which reads the sequence';
