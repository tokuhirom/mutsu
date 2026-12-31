use Test;

plan 20;

# `.HOW.archetypes` and its flags, asked again and again at one place.
class C { }
role R { }
enum E <a b>;
subset S of Int where * > 0;
sub nominalizable(Mu $t) { ?$t.HOW.archetypes.nominalizable }
sub composable(Mu $t)    { ?$t.HOW.archetypes.composable }
is (Int, C, S, Int:D, Str(Int), R, E).map({ nominalizable($_) }).join(','),
    'False,False,True,True,True,False,False', 'nominalizable';
is (Int, C, S, R, E).map({ composable($_) }).join(','),
    'False,False,False,True,False', 'composable';
is (Int, S, Int:D).map({ ?.HOW.archetypes.definite }).join(','), 'False,False,True', 'definite';
is (Int, Str(Int)).map({ ?.HOW.archetypes.coercive }).join(','), 'False,True', 'coercive';
dies-ok { Int.HOW.archetypes.no-such }, 'an unknown flag';
{
    my class Archetypes { method nominalizable { 'mine' }; method archetypes { self } }
    is Archetypes.new.archetypes.nominalizable, 'mine', 'own methods of these names';
}
{
    my role Asked { method archetypes(|) { 'role' } }
    my class D { }
    is ?D.HOW.archetypes.nominal, True, 'before a role is mixed in';
    D.HOW does Asked;
    is (^3).map({ D.HOW.archetypes }).join(','), 'role,role,role', 'and after';
}

# What an attribute of a fresh Proxy subclass object holds.
class P is Proxy {
    has $.n; has Int $.i; has @.a; has %.h; has $.d is default(4); has Str @.s;
    method new(:$n) is raw { callwith(FETCH => { 1 }, STORE => -> $, $ { }) }
}
for 1..2 {
    my $p := P.new;
    my $q := P.new;
    $p.VAR.a.push(1);
    $p.VAR.h<k> = 1;
    is $q.VAR.a.elems + $q.VAR.h.elems + P.new.VAR.a.elems, 0, "arrays and hashes of its own ($_)";
    is-deeply ($q.VAR.n, $q.VAR.i), (Any, Int), "type objects ($_)";
    is $q.VAR.d, 4, "its default ($_)";
    is $q.VAR.s.of, Str, "a typed array ($_)";
    dies-ok { $q.VAR.s.push(1) }, "which refuses another type ($_)";
}
{
    my class Q is P { has $.extra; has $!n = 3; method mine { $!n } }
    my $q := Q.new;
    is-deeply $q.VAR.extra, Any, 'an attribute of a subclass';
    is-deeply $q.VAR.n, Any, 'the one of the parent';
}
