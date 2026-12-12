use Test;

# A type object whose class declares its own `perl` or `raku` renders through
# it inside a container's `.raku` too, not only as `P.raku` (#21323). A CORE
# type object, or a user class with neither method, keeps its bare name.

plan 13;

class P { method perl { 'pp' } }
is P.raku, 'pp', 'the type object itself';
is [P].raku, '[pp]', 'inside an Array';
is (a => P).raku, ':a(pp)', 'as a Pair value';
is (P, 1).raku, '(pp, 1)', 'inside a List';
is {k => P}.raku, '{:k(pp)}', 'as a Hash value';

class R { method raku { 'rr' } }
is [R].raku, '[rr]', 'a user raku inside an Array';
is set(R).raku, 'Set.new(rr)', 'a user raku inside a Set';

class Q { }
is [Q].raku, '[Q]', 'a user class with neither method keeps its name';
is (Q => 1).raku, ':Q(1)', '... also as a Pair key';
is [Int, Str].raku, '[Int, Str]', 'CORE type objects keep their names';

# A type-object Pair or object-hash KEY renders by its name in parens, even
# when its class declares `perl`, as in rakudo.
is Pair.new(P, 7).raku, '(P) => 7', 'a type-object Pair key keeps its name';
my %oh{Mu};
%oh{P} = 1;
is %oh.raku, '(my Any %{Mu} = (P) => 1)', 'an object-hash type-object key keeps its name';
is [Pair.new(Q, 7)].raku, '[(Q) => 7]', 'a Pair with a type-object key inside an Array';
