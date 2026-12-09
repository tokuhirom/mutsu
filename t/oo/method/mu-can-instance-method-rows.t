use Test;

# ADR-11276 §9.225: `.can` on an instance or a type object of a user class is
# the late row `Mu.can` (`collect_can_methods`); the instance dispatcher no
# longer answers the name itself. Expectations are rakudo 2026.11's.

plan 14;

class A { method foo { 1 }; has $.bar }
class B is A { method foo { 2 } }

is B.new.can('foo').elems, 2, 'every candidate of the MRO, on an instance';
is B.new.can('bar').elems, 1, 'an attribute accessor';
is B.new.can('nope').elems, 0, 'a method no class has';
is B.new.can('').elems, 0, 'an empty name';
is B.can('foo').elems, 2, 'every candidate of the MRO, on a type object';
is B.can('bar').elems, 1, 'an accessor on a type object';
is B.can('nope').elems, 0, 'a missing method on a type object';
is B.new.can('foo')[0](B.new), 2, 'the first candidate is the nearest';
is B.can('foo')[1](B.new), 1, "the second is the parent's";

{
    my $m = 'can';
    is B.new."$m"('foo').elems, 2, 'can through a dynamic name';
}

ok B.new.can('Str'), 'a built-in method of Mu';
ok B.can('Str'), 'a built-in method of Mu on a type object';

class Own { method can($name) { 'own:' ~ $name } }
is Own.new.can('x'), 'own:x', "a class's own can wins";

ok A.^can('foo'), 'the metamethod form is unaffected';
