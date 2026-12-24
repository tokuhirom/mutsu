use Test;

# An invocant written as a type alone constrains the call (#23423): mutsu kept
# it only with a `:D` or `:U`.

plan 20;

my class Base { }
my class Derived is Base {
    method wrong(Int: ) { 'called' }
    method wrong-arg(Int: $x) { 'called' }
    method wrong-ret(Str: --> Int) { 5 }
    method named(Int $s: ) { 'called' }
    method right(Base: $x) { "$x" }
    method own(Derived: ) { 'own' }
    multi method pick(Base: ) { 'base' }
    multi method pick(Derived: ) { 'derived' }
    multi method pick(Base: $x) { 'base 1' }
    multi method pick(Derived: $x) { 'derived 1' }
}

throws-like { Derived.new.wrong }, X::TypeCheck::Binding, message => /"parameter '<anon>'; expected Int but got Derived"/;
throws-like { Derived.new.named }, X::TypeCheck::Binding, message => /"parameter '\$s'; expected Int but got Derived"/;
throws-like { Derived.wrong-arg(1) }, X::TypeCheck::Binding;
throws-like { Derived.wrong-ret }, X::TypeCheck::Binding;
dies-ok { Derived.named }, 'a named invocant given a type object';
is Derived.right(3), '3', 'an inherited type';
is Derived.own, 'own', 'the class itself';
is Derived.pick, 'derived', 'the narrower candidate is chosen';
is Derived.new.pick(1), 'derived 1', 'also with an argument';
is Derived.^lookup('own').arity, 1, 'arity';

my role Named { method who(Named: ) { self.^name } }
my class HasName does Named { }
is HasName.who, 'HasName', 'a role as the invocant type';

my method plus(Int: ) { self + 1 }
is 3.&plus, 4, 'a method called as .&m';
dies-ok { "a".&plus }, 'on another type';

# A Junction argument is matched with its own parameter, not the invocant.
my class Whole {
    method typed(Whole: Mu $x) { $x.^name }
    method named(Whole $s: Mu $x) { $x.^name }
    method threaded(Whole: $x) { $x.^name }
    proto method p(Whole: Mu $x) {*}
    multi method p(Whole: Mu $x) { $x.^name }
    multi method m(Whole: $x) { 'any' }
    multi method m(Whole: Junction $x) { 'junction' }
    has $.x;
    method new(Whole: Mu $x) { self.bless(:$x) }
}
is Whole.typed(1|2), 'Junction', 'Mu after a type-only invocant';
is Whole.named(1|2), 'Junction', 'Mu after a named invocant';
is Whole.threaded(1|2).raku, 'any("Int", "Int")', 'an Any parameter is threaded';
is Whole.p(1|2), 'Junction', 'a proto with an invocant type';
is Whole.m(1|2), 'junction', 'a multi with a Junction candidate';
is Whole.new(1|2).x.^name, 'Junction', 'a constructor';
is (Any but role { multi method w(Any: $) { 'any' }; multi method w(Any: Junction $) { 'junction' } }).w(1|2),
    'junction', 'a mixed-in role';
