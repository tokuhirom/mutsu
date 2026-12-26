use Test;

# A parameter's type arguments name the types of the scope the signature is
# written in, also in an `EVAL` that runs in a block another routine calls
# (#24363).

plan 6;

sub call(&code) { code() }

is call({ EVAL 'my role O[::T] { }; my class C1 does O[Int] { }; my sub f(O[Int] $x) { 2 }; f(C1.new)' }),
    2, 'a parameterized `my role`';
is call({ EVAL 'my class C1 { }; my sub f(Array[C1] $x) { 2 }; f(Array[C1].new)' }),
    2, 'a `my class` as a type argument';
is call({ EVAL 'my class C1 { }; my sub f(Hash[C1,Int] $x) { 2 }; f(Hash[C1,Int].new)' }),
    2, 'one of several type arguments';
is call({ EVAL 'my class C1 { }; my multi f(Array[C1] $x) { 2 }; my multi f($x) { 3 }; f(Array[C1].new)' }),
    2, 'a `multi` candidate';
is call({ EVAL 'my class C1 { }; my sub f(--> Array[C1]) { Array[C1].new }; f().^name' }),
    'Array[C1]', 'a return type';

class E { }
module M {
    my subset E of Int;
    our sub f(Array[E] $x) { $x.elems }
    our sub g { Array[E].new(1) }
}
is M::f(M::g()), 1, "a module's own subset beside a class of the same name";
