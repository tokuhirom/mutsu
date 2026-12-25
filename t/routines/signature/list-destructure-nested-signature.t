use v6;
use Test;

# A nested signature in a declaration with `=` takes one value of the list and
# lists what is in it, whatever that value is (#24314).

plan 56;

{ my ($a, [$b, $c]) = 1, [2, 3]; is-deeply ($a, $b, $c), (1, 2, 3), '[$b, $c]' }
{ my ($a, [$b, *@c]) = 1, [2, 3, 4]; is $b, 2, '[$b, *@c]: the scalar'; is-deeply @c, [3, 4], '... and the rest' }
{ my ($a, ($b, *@c)) = 1, (2, 3, 4); is $b, 2, '($b, *@c): the scalar'; is-deeply @c, [3, 4], '... and the rest' }
{ my ($a, [$b, **@c]) = 1, [2, (3, 4)]; is-deeply @c, [(3, 4),], '**@c keeps the list' }
{ my ($a, [*@c]) = 1, [2, 3]; is-deeply @c, [2, 3], '[*@c]' }
{ my ([$a, $b], $c) = [1, 2], 3; is-deeply ($a, $b, $c), (1, 2, 3), 'the array first' }
{ my ([[$a, $b], $c], $d) = [[1, 2], 3], 4; is-deeply ($a, $b, $c, $d), (1, 2, 3, 4), 'two levels' }
{
    my ($a, [$b, [$c, *@d]], *@e) = 1, [2, [3, 4, 5]], 6, 7;
    is-deeply ($a, $b, $c), (1, 2, 3), 'two levels with rests: the scalars';
    is-deeply @d, [4, 5], '... the inner rest';
    is-deeply @e, [6, 7], '... the outer rest';
}
{ my ($a, [$b, $c], $d) = 1, [2, 3, 4], 5; is-deeply ($b, $c, $d), (2, 3, 5), 'values left over in the group' }
{ my ([$a, $b]) = 1, 2; is $a, 1, 'a group alone takes the first value'; nok $b.defined, '... only' }

# The value is no list, too short, or missing.
{ my ($a, ($b, $c), $d) = 1, 2, 3; is $b, 2, 'a single value'; nok $c.defined, '... has no second'; is $d, 3, '... and the next is right' }
{ my ($a, ($b, ($c, $d)), $e) = 1, 2, 5; is $b, 2, 'a single value, two levels'; nok $d.defined, '... nothing inside'; is $e, 5, '... the next is right' }
{ my ($a, ($b, @c)) = 1; nok $b.defined, 'no value'; is @c.elems, 0, '... and no rest' }
{ my ($a, @b, ($c, $d)) = 1, 2, 3; is-deeply @b, [2, 3], 'an array before the group takes the rest'; nok $c.defined, '... and the group gets nothing' }
{ my ($a, (), $b) = 1, 2, 3; is $b, 2, 'an empty group takes no value' }
{ my ($a, [$b, $c]) = 1, 'xy'; is $b, 'xy', 'a string is one value' }

# Other sources.
{ my ($a, [$b, $c]) = 1, { x => 1, y => 2 }; ok $b ~~ Pair && $c ~~ Pair, 'the pairs of a hash' }
{ my ($a, [$b, $c]) = 1, (1..Inf).map(* + 1); is-deeply ($b, $c), (2, 3), 'an endless sequence' }
{ my ($a, ($b, $c)) = 1, gather { take 1; take 2 }; is-deeply ($b, $c), (1, 2), 'a gather' }
{ my @x = 2, 3; my ($a, [$b, *@c]) = 1, @x; $b = 9; @c[0] = 8; is-deeply @x, [2, 3], 'the source is not written' }

# What the elements carry.
{ my ($a, (Int $b, Str $c)) = 1, (2, 'x'); is-deeply ($b, $c), (2, 'x'), 'types' }
throws-like { my ($a, (Int $b, Str $c)) = 1, ('x', 2) }, X::TypeCheck::Assignment, 'a type that does not match';
{ my Int ($a, [$b, $c]) = 1, [2]; is $b, 2, 'the type of the declaration'; ok $c === Int, '... and its type object' }
throws-like { my Int ($a, [$b, $c]) = 1, [2, 'x'] }, X::TypeCheck::Assignment, '... is checked inside';
{ my ($a, [$b where 2, $c]) = 1, [2, 3]; is $c, 3, 'where' }
dies-ok { my ($a, [$b where 5, $c]) = 1, [2, 3] }, 'a where that does not match';
{ my ($a, ['x', $c]) = 1, ['x', 3]; is $c, 3, 'a literal' }
{ my ($, [$, $c]) = 1, [2, 3]; is $c, 3, 'anonymous variables take their value' }
{ my ($a, [\b, \c]) = 1, [2, 3]; is-deeply (b, c), (2, 3), 'sigilless' }
{ my ($a, [&f, $c]) = 1, [{ 5 }, 3]; is f(), 5, 'a & variable' }
{ my ($c, :a([$b, $d])) = 1, [2, 3]; is-deeply ($b, $d), (2, 3), 'a renamed group' }

# A variable that is destructured as well.
{ my ($a, $b [$c, $d], $e) = 1, [2, 3], 4; is-deeply ($b, $c, $d, $e), ($[2, 3], 2, 3, 4), '$b [$c, $d]' }
{ my ($a, $b ($c, $d), $e) = 1, (2, 3), 4; is-deeply ($c, $d, $e), (2, 3, 4), '$b ($c, $d)' }
{ my ($a, @b [$c, $d]) = 1, 2, 3; is-deeply (@b[], $c, $d), ([2, 3], 2, 3), '@b [$c, $d]' }

# state, our, and the value of the declaration.
sub counted { state ($a, [$b, $c]) = 1, [2, 3]; $b++ + $c }
counted;
is counted(), 6, 'state runs once';
{ our ($oa, [$ob, $oc]) = 1, [2, 3]; is $OUR::oc, 3, 'our' }
is (my ($p, [$q, $r]) = 1, [2, 3]).elems, 2, 'the declaration has one value for the group';
is-deeply (my ($s, ($t, $u)) = 1, (2, 3))[1], (2, 3), '... which is what it was given';
my @closures;
for ^2 { my ($a, [$b, $c]) = $_, [$_ + 1, $_ + 2]; @closures.push: { $b } }
is-deeply @closures.map({ .() }).List, (1, 2), 'each iteration has its own variables';

# A composed array in the list of an assignment is a new array: it takes the
# rest, and the variables written in it nothing.
{
    my ($a, $b, $c, $d) = Nil, 7, 8, 9;
    my $value = (($a, [$b, $c], $d) = 1, 2, 3);
    is-deeply ($a, $b, $c), (1, 7, 8), 'variables inside an array composer keep their values';
    nok $d.defined, '... and what follows gets nothing';
    is-deeply $value[1], [2, 3], '... the array has the rest';
}
{ (my $a, [my $b, my $c]) = 1, [2, 3]; is $a, 1, 'an array of declarations' }
{ (my $a, (my $b, my @c), my $d) = 1, 2, 3, 4; is-deeply ($a, $b, @c[], $d), (1, 2, [3], 4), 'a list of declarations' }
