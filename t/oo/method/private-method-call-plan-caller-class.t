use Test;

# #18831 through the method-call plan (ADR-15737 D1): a plan is keyed by the
# receiver's class, the method and the argument types, but an unqualified
# `self!m` names the calling class's own `!m`. A plan recorded for the
# subclass's own call must not answer a parent method's call on the same
# receiver, also after a registry write cleared every plan.
plan 6;

class Parent {
    method !secret(Int $x) { "parent $x" }
    method reveal(Int $x) { self!secret($x) }
}
class Child is Parent {
    method !secret(Int $x) { "child $x" }
    method own(Int $x) { self!secret($x) }
}

is Child.new.reveal(1), 'parent 1', 'parent method, first call';
EVAL 'our sub private-plan-probe() { 1 }; private-plan-probe()';
is Child.new.own(1), 'child 1', 'child method after a registry write';
is Child.new.reveal(2), 'parent 2', 'parent method after the child method';
is Child.new.own(2), 'child 2', 'child method again';

class Solo {
    method !only(Int $x) { "solo $x" }
    method go(Int $x) { self!only($x) }
}
class SoloKid is Solo { }
is SoloKid.new.go(1), 'solo 1', 'one private method in the MRO';
is SoloKid.new.go(2), 'solo 2', 'and again (planned)';
