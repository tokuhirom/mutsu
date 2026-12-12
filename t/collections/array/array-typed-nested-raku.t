use Test;

# `.raku` of a typed array or hash nested in another aggregate keeps its
# type, as at the top level (#20676).

plan 12;

my Int @t = 1, 2;
my Int %h = a => 1;
my @u = 1, 2;

is @t.raku, 'Array[Int].new(1, 2)', 'top level';
is (@t, 1).raku, '(Array[Int].new(1, 2), 1)', 'in a List';
is [@t,].raku, '[Array[Int].new(1, 2),]', 'in an Array';
is (:k(@t)).raku, ':k(Array[Int].new(1, 2))', 'as a Pair value';
is (@t,).raku, '(Array[Int].new(1, 2),)', 'the lone element of a List';
is (@u, @t).raku, '([1, 2], Array[Int].new(1, 2))', 'next to an untyped array';

my Array[Int] @n = (@t,);
is @n.raku, 'Array[Array[Int]].new(Array[Int].new(1, 2))', 'in a typed array';

is (%h, 1).raku, '((my Int % = :a(1)), 1)', 'a typed hash in a List';
is (:k(%h)).raku, ':k((my Int % = :a(1)))', 'a typed hash as a Pair value';
is [%h, 1].raku, '[(my Int % = :a(1)), 1]', 'a typed hash in an Array shows no $';
my $hi = %h;
is ($hi, 1).raku, '($(my Int % = :a(1)), 1)', 'an itemized typed hash in a List keeps its $';
my $ai = @t;
is ($ai, 1).raku, '(Array[Int].new(1, 2), 1)', 'an itemized typed array shows no $';
