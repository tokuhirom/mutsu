use Test;

# `.minpairs` / `.maxpairs` compare the values of the receiver's `.pairs`,
# whatever its type, and take an optional comparator (#23074).

plan 27;

is-deeply (3, 1, 2).Seq.minpairs, (1 => 1,), 'minpairs of a Seq';
is-deeply (3, 1, 2).map(* + 0).maxpairs, (0 => 3,), 'maxpairs of a map';
is-deeply (gather { take 2; take 1 }).minpairs, (1 => 1,), 'minpairs of a gather';
is-deeply (1..3).minpairs, (0 => 1,), 'minpairs of a Range';
is-deeply (1..3).maxpairs, (2 => 3,), 'maxpairs of a Range';
is-deeply ().Seq.minpairs, (), 'an empty Seq has none';
is-deeply (1, 2, 1).minpairs, (0 => 1, 2 => 1), 'ties are all listed';

is-deeply (3, Int, 1).minpairs, (2 => 1,), 'an undefined element is left out';
is-deeply (Int, Str).minpairs, (), 'only undefined elements';
is-deeply { a => 1, b => Int }.minpairs, (a => 1,), 'an undefined Hash value';
is-deeply (1, NaN).minpairs, (0 => 1,), 'NaN is ordered as `cmp` does';

is-deeply (3, 1, 2).minpairs(-*), (0 => 3,), 'a one-argument &by is a sort key';
is-deeply (3, 1, 2).maxpairs(-*), (1 => 1,), '... for maxpairs';
is-deeply (3, 1, 2).minpairs({ $^b <=> $^a }), (0 => 3,), 'a two-argument &by compares';
is-deeply (10, 9).minpairs(&infix:<leg>), (0 => 10,), 'an operator as &by';
is-deeply { a => 1, b => 0 }.minpairs(-*), (a => 1,), '&by gets the values of a Hash';
is-deeply bag(1, 1, 2).minpairs(-*), (1 => 2,), '... and the weights of a Bag';
is-deeply (3, 1, 2).minpairs(:foo), (1 => 1,), 'an unknown named argument is ignored';
is-deeply (3, 1).minpairs(-*, :foo), (0 => 3,), '... next to a &by too';
throws-like { (3, 1).minpairs(1) }, X::Multi::NoMatch, 'a &by that is not Callable';
throws-like { (3, 1).minpairs(-*, -*) }, X::Multi::NoMatch, 'two positionals';
throws-like { Int.minpairs }, X::Multi::NoMatch, 'a type object';

is-deeply (a => 1).minpairs, (a => 1,), 'a Pair is its own pairs';
is-deeply 5.minpairs, (0 => 5,), 'a scalar is a one-element list';
{
    my class C { method pairs { (a => 3, b => 1) } }
    is-deeply C.new.minpairs, (b => 1,), 'a class with its own `pairs`';
}
{
    my @a = 3, 1;
    .value = 9 for @a.minpairs;
    is-deeply @a, [3, 9], 'the value of an Array pair is the element';
}
{
    my %h = a => 3, b => 1;
    .value++ for %h.maxpairs;
    is-deeply %h, { a => 4, b => 1 }.Hash, '... and of a Hash pair';
}
