use Test;

# ADR-11276 §9.224: `Mu.isa` of an instance of a user class is the late row
# `Mu.isa` (`mu_isa_late`), as for a type object; the instance dispatcher no
# longer answers the name itself. Expectations are rakudo 2026.11's.

plan 12;

class A { }
class D is A { }
role R { }
class C does R { }

ok D.new.isa(A), 'an instance isa its parent';
ok D.new.isa(D), 'an instance isa its own class';
ok D.new.isa(Any), 'an instance isa Any';
ok D.new.isa(Mu), 'an instance isa Mu';
ok D.new.isa('A'), 'the type may be named by a string';
nok A.new.isa(D), 'a parent instance is not its child';
nok C.new.isa(R), 'a role is not a class to isa';
ok C.new.isa(C), 'a class composing a role isa itself';

{
    my $m = 'isa';
    ok D.new."$m"(A), 'isa through a dynamic name';
}

class B is A { method isa($x) { 'own' } }
is B.new.isa(A), 'own', "a class's own isa wins";

my grammar G { token TOP { a } }
ok G.parse('a').isa(Match), "an anonymous grammar's cursor isa Match";

nok D.new.isa(Int), 'an unrelated type is not an ancestor';
