use Test;

# A type object whose class declares its own `perl` or `raku` renders through
# it inside a container's `.raku` too, not only as `P.raku` (#21323). A CORE
# type object, or a user class with neither method, keeps its bare name.

plan 10;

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
