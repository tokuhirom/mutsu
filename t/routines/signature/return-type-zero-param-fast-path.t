use Test;

plan 24;

# A parameterless named sub whose return type names nothing an activation
# binds takes the fast call path and checks its result there (ADR-21102
# §2.5). Each case is called more than once, since the first call of a name
# resolves it through the general path and later calls hit the fast path.

class Foo { }
class Bar is Foo { }

sub mk(--> Foo) { Foo.new }
is mk().^name, 'Foo', 'an instance passes, first call';
is mk().^name, 'Foo', 'an instance passes, repeated call';

sub sub-inst(--> Foo) { Bar.new }
is sub-inst().^name, 'Bar', 'a subclass instance passes';
is sub-inst().^name, 'Bar', 'a subclass instance passes again';

sub bad(--> Foo) { 42 }
throws-like { bad() }, X::TypeCheck::Return, 'a mismatch fails';
throws-like { bad() }, X::TypeCheck::Return, 'a mismatch fails again';

sub ret-bad(--> Foo) { return 42 }
throws-like { ret-bad() }, X::TypeCheck::Return, 'an explicit return mismatch fails';
throws-like { ret-bad() }, X::TypeCheck::Return, 'an explicit return mismatch fails again';

sub ret-ok(--> Foo) { return Foo.new; 42 }
is ret-ok().^name, 'Foo', 'an explicit return passes';
is ret-ok().^name, 'Foo', 'an explicit return passes again';

sub type-obj(--> Foo) { Foo }
ok type-obj() =:= Foo, 'the type object passes';
ok type-obj() =:= Foo, 'the type object passes again';

sub nil(--> Foo) { Nil }
ok nil() === Nil, 'Nil passes';
ok nil() === Nil, 'Nil passes again';

sub failing(--> Foo) { fail 'nope' }
ok failing() ~~ Failure, 'a Failure passes';
ok failing() ~~ Failure, 'a Failure passes again';

sub arr(--> Array[Int]) { Array[Int].new(1, 2) }
is arr().join(','), '1,2', 'a parameterized type passes';
is arr().join(','), '1,2', 'a parameterized type passes again';

sub arr-bad(--> Array[Int]) { [1, 2] }
throws-like { arr-bad() }, X::TypeCheck::Return, 'a parameterized mismatch fails';
throws-like { arr-bad() }, X::TypeCheck::Return, 'a parameterized mismatch fails again';

sub definite(--> Nil) { 42 }
ok definite() === Nil, 'a definite return spec still yields its value';
ok definite() === Nil, 'a definite return spec still yields its value again';

module M {
    class C { }
    our sub make(--> C) { C.new }
    our sub twice { make().^name ~ make().^name }
}
is M::twice(), 'M::CM::C', 'a package sub resolves its type in its package';
is M::twice(), 'M::CM::C', 'and again';
