use Test;

# #25715: what a method object answers about its declaration.

plan 19;

class A {
    method plain { }
    method detail is implementation-detail { }
    submethod sub-one { }
    method infix:<+> { }
    multi method m(1) { }
    multi method m(2) is implementation-detail { }
    proto method p(|) is implementation-detail {*}
    multi method p(1) { }
    proto method busy(|) { my $n = 5; {*} }
    multi method busy(1) { }
}
role R { method from-role is implementation-detail { } }
class B does R { }

my $plain = A.^find_method('plain');
nok $plain.is-implementation-detail, 'a method without the trait';
ok A.^find_method('detail').is-implementation-detail, 'a method with it';
ok A.^lookup('detail').is-implementation-detail, '... from .^lookup';
ok B.^find_method('from-role').is-implementation-detail, 'a method a role gave';
ok A.^find_method('p').is-implementation-detail, 'a proto method';
is-deeply A.^find_method('m').candidates.map(*.is-implementation-detail).List, (False, True),
    'each candidate of a multi method for itself';
nok Int.^find_method('abs').is-implementation-detail, 'a core method';

is-deeply $plain.prec, {}, 'a method has no precedence';
is $plain.precedence, '', '... nor a level';
is $plain.associative, '', '... nor an associativity';
is-deeply A.^find_method('sub-one').prec, {}, 'nor has a submethod';
is A.^find_method('infix:<+>').prec<assoc>, 'left', 'a method named as an operator has that of the operator';

nok $plain.soft.defined, '.soft';
nok $plain.onlystar, 'a plain method is no {*}';
ok A.^find_method('m').onlystar, 'the dispatcher of a multi method is';
nok A.^find_method('busy').onlystar, 'a proto that does more is not';
throws-like { $plain.leave }, X::NYI, 'a method cannot be left', message => /'Method.leave()'/;

sub hidden-one is implementation-detail { }
my $clone = &hidden-one.clone;
ok $clone.is-implementation-detail, 'the clone of a sub keeps the trait';
proto sub family(|) is implementation-detail {*}
multi sub family(1) { }
ok &family.is-implementation-detail, 'a proto sub has it';
