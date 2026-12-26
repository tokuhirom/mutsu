use Test;

# Two members of one enum can hold the same number or string: they stay two
# members, and a lookup by the value finds the later one.
plan 27;

enum Twin (one => 1, uno => 1, two => 2);

is Twin(1).key, 'uno', 'a value finds the later of two members';
is Twin(1e0).key, 'uno', '... also written as a Num';
is Twin("1").key, 'uno', '... and as a Str';
is Twin.^enum_from_value(1).key, 'uno', '... and through the metaclass';
is Twin(one).key, 'one', 'a member is itself';

nok uno ~~ one, 'a member does not match the other one';
ok one ~~ one, 'a member matches itself';
ok 1 ~~ one, 'a number matches a member of that value';
is (do given uno { when one { 'one' }; when uno { 'uno' } }), 'uno',
    '`when` takes the branch of the member';
is (one, uno, two).first(uno).key, 'uno', '.first finds the member';
is (one, uno, two).grep(one).elems, 1, '.grep keeps the member only';
is (one, uno).first(uno, :k), 1, '... and its position';
ok one == uno, 'the members are equal as numbers';
ok one eqv uno, '... and eqv';
nok one === uno, '... but not identical';

enum Half (h => 1.5, i => 1.5, j => 2.5);
is Half(1.5).key, 'i', 'a Rat value finds the later member';
nok i ~~ h, 'members with Rat values are told apart';
is h +| j, 3, 'a Rat value is truncated by +|';
is h +< 1, 2, '... and by +<';
is (1, 2, 3)[h], 2, '... and in a subscript';
is (1, 2, 3).head(h), (1,), '... and as a count';
is 'abc'.substr(h), 'bc', '... and as a position';

enum Word (p => 'x', q => 'x', n => '3');
is Word('x').key, 'q', 'a Str value finds the later member';
throws-like { (p, q).sum }, X::Str::Numeric, 'a sum of text that is no number dies';
is (n, n).sum, 6, 'a sum of text that is a number';

enum Three «:c(3) d»;
is c.polymod(2).raku, '(1, 1).Seq', '.polymod of an Int member gives Ints';
throws-like { Three.max }, X::Multi::NoMatch, '.max needs an instance';
