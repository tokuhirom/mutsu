use Test;
use lib 't/lib';

# A class that a body first stubs and then defines is one type: the types it
# declares are found from its methods, wherever the module is loaded from.
plan 7;

my class A { ... }
my class A { my class C { method z { 1 } }; method m { C.new.z } }
is A.new.m, 1, 'a stubbed class of the program';

role R {
    my class B { ... }
    my class B { my class C { method z { 2 } }; method m { C.new.z } }
    method t { B.new.m }
}
class K does R { }
is K.t, 2, 'a stubbed class of a role body';

module M {
    my class D { ... }
    my class D { my class C { method z { 3 } }; method m { C.new.z } }
    our sub t { D.new.m }
}
is M::t(), 3, 'a stubbed class of a module body';

sub load { require ::('StubbedClassInRoleUser') }
my $loaded = load();
is $loaded.outer-inner.answer, 42, 'a role of a module that a routine loads';
is (try $loaded.outer-inner.^name.contains('Inner')), True, 'its name';
is do { (require ::('StubbedClassInRoleUser')).outer-inner.answer }, 42, 'loaded again in a block';

sub load-constant { require ::('ConstantReturnInClass') }
lives-ok { load-constant() }, 'a module that a routine loads finds its own constant as a return type';
