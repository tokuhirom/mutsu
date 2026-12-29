use Test;

# A `method` declared inside an expression of a class body belongs to the class.

plan 11;

my @said;
class A { @said.push: (method m { 5 }).name }
is A.m, 5, 'a method in an argument';
is @said, ['m'], 'the statement has the method as its value';

class B { (method m { 5 }) }
is B.m, 5, 'a method in parentheses';

class C { method m { 5 }(C) }
is C.m, 5, 'a method called where it is declared';

my $got;
class D { $got = method m($a) { $a }(D, 7) }
is D.m(2), 2, 'a method with a parameter';
is $got, 7, 'the call had its own argument';

class E { (method m { $.v }); has $.v = 3 }
is E.new.m, 3, 'before the attribute it reads';

class F { (multi method m(Int) { 5 }); (multi method m(Str) { 6 }) }
is (F.m(1), F.m('a')), (5, 6), 'multi methods';

class G is B { }
is G.m, 5, 'an inherited one';

class H {
    class I { (method m { 5 }) }
    (method n { 6 })
}
is (H.n, H::I.m), (6, 5), 'a nested class has its own';
nok H.^can('m'), 'which the outer class does not get';
