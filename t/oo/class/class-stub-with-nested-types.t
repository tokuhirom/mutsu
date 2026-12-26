use Test;

# A stub and its definition are one class, also for the types in its body.

{
    my class C {...}
    my class C { my class In { }; method m { In.new.^name } }
    is C.new.m, 'C::In', 'a `my class` in a stubbed `my class`';
}
{
    my class C {...}
    my class C { class In { }; method m { In.new.^name } }
    is C.new.m, 'C::In', '... an `our` one';
}
{
    my role C {...}
    my role C { my class In { method q { 1 } }; method m { In.new.q } }
    is C.new.m, 1, '... in a stubbed role';
}
{
    my grammar G {...}
    my grammar G { my class A { method TOP($/) { make 7 } }; token TOP { a }; method go { self.parse('a', actions => A).made } }
    is G.go, 7, '... in a stubbed grammar';
}
{
    my class C {...}
    { my class C { method m { 'in' } }; is C.m, 'in', 'a class of an inner block does not complete the stub' }
    my class C { my class In { method z { 9 } }; method m { In.z } }
    is C.m, 9, '... the one beside it does';
}
is (for ^2 { my class C {...}; my class C { my class In { method z { 9 } }; method m { In.z } }; C.m }).join, '99', 'in a loop';

my class Top {...}
sub use-top { Top.m }
my class Top { my class In { method z { 8 } }; method m { In.z } }
is use-top, 8, 'at the top of the file';

role R {
    my class C {...}
    my role H { has C $.c is rw }
    my class C { my class In does H { }; method m { my $i = In.new; $i.c = C.new; $i.c.^name } }
    method go { C.new.m }
}
class Z does R { }
class Y does R { }
is Z.go ~ Y.go, 'R::CR::C', 'in a role two classes do';

sub in-routine {
    my class T {
        my subset S of Int where 3;
        method m { (3 ~~ S, 4 ~~ S) }
        method p(S $x) { $x }
    }
    (|T.m, T.p(3))
}
is-deeply in-routine(), (True, False, 3), 'a `my subset` in a class of a routine';

{
    my class B1 does Blob[uint8] is repr('VMArray') {
        multi method c(::?CLASS $_) is default { 'self' }
        multi method c(Blob $_) { 'blob' }
    }
    is B1.c(B1.new(1, 2)), 'self', 'a class that does `Blob[uint8]` is narrower than `Blob`';
    is B1.c(Blob.new(1)), 'blob', '... which takes the rest';
}

done-testing;
