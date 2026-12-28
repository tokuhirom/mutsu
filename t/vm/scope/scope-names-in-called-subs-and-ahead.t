use Test;

# The code of a sub means what is declared where it is written, not what its
# caller declares by the same name.
my package P { our $q = 4; our sub g { 4 } }
my class C { our $q = 4; method g { 4 } }
class Plain { our $q = 4; method g { 4 } }
sub variable { EVAL '$P::q' }
sub routine { EVAL 'P::g()' }
sub stash-key { EVAL 'P::<$q>' }
sub written-stash-key { P::<$q> }
sub method-call { EVAL 'C.g' }
sub class-variable { EVAL '$C::q' }
sub own-variable { EVAL 'my $z; $P::q + 1' }
sub plain { EVAL('Plain.g') ~ EVAL('Plain.new.g') ~ EVAL('$Plain::q') }
{
    my package P { our $q = 5; our sub g { 5 } }
    my class C { our $q = 5; method g { 5 } }
    my class Plain { our $q = 5; method g { 5 } }
    is variable, 4, 'a variable of a package in an EVAL of a called sub';
    is routine, 4, 'a routine of a package';
    is stash-key, 4, 'a key of the stash';
    is written-stash-key, 4, 'a key of the stash without an EVAL';
    is method-call, 4, 'a method of a class';
    is class-variable, 4, 'a variable of a class';
    is own-variable, 5, 'beside a variable of the EVAL';
    is plain, 444, 'an `our` class that the caller hides';
    is P::<$q> ~ P::g() ~ C.g, 555, 'the block itself has its own';
    is EVAL('P::<$q> ~ P::g() ~ C.g'), 555, 'and so does an EVAL in it';
}

# A routine of a class is there ahead of the class.
is Ahead::f(), 1, 'an `our sub` called ahead of its class';
class Ahead { our sub f { 1 } }

# A code variable ends with its scope.
throws-like '{ my &inner = { 3 } }; inner()', X::Undeclared::Symbols,
    'a code variable called behind its block';
throws-like '{ sub inner { 3 } }; inner()', X::Undeclared::Symbols,
    'a sub called behind its block';
is EVAL('my &inner = { 3 }; { inner() }'), 3, 'called in a nested block';
is EVAL('sub f(&cb) { cb(1) }; f({ $_ + 1 })'), 2, 'a `&` parameter';

# A wrap put on a routine ahead of its declaration stays.
&Wrapped::f.wrap({ 3 + callsame });
module Wrapped { our sub f { 1 } }
is Wrapped::f(), 4, 'a module\'s routine wrapped ahead of the module';
is &Wrapped::f(), 4, 'called through its code object';
&WrappedClass::f.wrap({ 3 + callsame });
class WrappedClass { our sub f { 1 } }
is WrappedClass::f(), 4, 'a class\'s routine wrapped ahead of the class';
for 1..2 {
    module InLoop { our sub f { 1 } }
    &InLoop::f.wrap({ 3 + callsame });
    is InLoop::f(), 4, 'a wrap in a loop is put on once per pass';
}
{
    module WrappedLater { our sub f { 1 } }
    &WrappedLater::f.wrap({ 3 + callsame });
    is WrappedLater::f(), 4, 'wrapped behind the module';
    my &code = &WrappedLater::f;
    is code(), 4, 'read as a value';
}

# A type or a constant of a scope beside an outer sigilless variable.
{
    my \Dir = 5;
    {
        my class Dir { }
        is ::('Dir').^name, 'Dir', 'an indirect name means the inner class';
        my $name = 'Dir';
        is ::($name).^name, 'Dir', 'a computed one too';
        sub nested { ::('Dir').^name }
        is nested, 'Dir', 'and in a sub';
    }
    is ::('Dir'), 5, 'the variable is back behind the block';
}
{
    my \L = 42;
    module Q {
        constant L = Array;
        our sub declared { my L[Int] $x .= new; $x.^name }
        our sub term { L[Int].^name }
        our sub parameter { sub h(L[Int] $x) { $x.^name }; h(Array[Int].new) }
    }
    is Q::declared, 'Array[Int]', 'a parameterized constant as the type of a variable';
    is Q::term, 'Array[Int]', 'as a term';
    is Q::parameter, 'Array[Int]', 'as the type of a parameter';
    module R {
        constant L = 3;
        our sub interpolated { ~("333" ~~ / <{L}> /) }
        our sub asserted { ~("333" ~~ / 3 <?{ L == 3 }> /) }
    }
    is R::interpolated, '3', 'a constant in code of a regex';
    is R::asserted, '3', 'in an assertion of a regex';
}

done-testing;
