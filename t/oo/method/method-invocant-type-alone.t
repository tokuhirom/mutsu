use Test;

# An invocant written as a type alone constrains the call (#23423): mutsu kept
# it only with a `:D` or `:U`.

plan 13;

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
