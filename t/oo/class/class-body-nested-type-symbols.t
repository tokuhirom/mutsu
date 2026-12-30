use Test;

# `$G::x`, `G::f()`, `G::z` and `G::` in the code of a class name the type `G`
# that the class declares, also where the scope around it has a `G` of its own.
# Each expected text is what Rakudo prints.

plan 21;

{
    my class G { our $x = 1; our @a = 1; our sub f { 1 };
    constant z = 1 };
    my class C { my class G { our $x = 2; our @a = 2, 3; our sub f { 4 };
    constant z = 5 };
    method k { ($G::x, @G::a.elems, G::f(), &G::f(), G::z) } };
    is (C.k).join(' '), '2 2 4 4 5', 'the symbols of a nested class';
}

{
    class C { class G { our $x = 2; our sub f { 4 };
    constant z = 5 };
    method k { ($G::x, G::f(), &G::f(), G::z) } };
    is (C.k).join(' '), '2 4 4 5', 'of an our-scoped one';
}

{
    class D { class G { our $n = 0; our @a = 1, 2; our %h = a => 1 };
    method k { $G::n++; $G::n += 2; @G::a.push(3); @G::a[0] = 9; %G::h<b> = 2; self } };
    D.k;
    is ($D::G::n, |@D::G::a, %D::G::h.elems).join(' '), '3 9 2 3 2', 'stores from a method';
}

{
    class E { class G { our $x = 2 };
    method k { temp $G::x = 3; $G::x } };
    is (E.k, $E::G::x).join(' '), '3 2', 'temp puts the value back';
}

{
    class F { class G { our $n = 7 };
    has $.a = $G::n; };
    is (F.new.a).join(' '), '7', 'an attribute default';
}

{
    class H { package G { our sub f { 2 };
    our $x = 3 };
    method k { (G::f(), $G::x) } };
    is (H.k).join(' '), '2 3', 'a package in a class';
}

{
    class J { class J { our $x = 2; our sub f { 3 };
    constant z = 4 };
    method k { ($J::x, J::f(), J::z, &J::f()) } };
    is (J.k).join(' '), '2 3 4 3', 'a nested class of the same name';
}

{
    my enum G <p q>; my class C { my enum G <r s>; method k { (|G::.keys.sort, G::<r>, G::{"s"}, G::<p>:exists) } };
    is (C.k).join(' '), 'r s r s False', 'the stash of a nested enum';
}

{
    my role R { my enum G <r s>; method k { G::.keys.sort } };
    my class C does R { };
    is (C.k).join(' '), 'r s', 'in a role';
}

{
    my enum G <p q>; my @seen; my class C { my enum G <r s>; @seen = G::.keys.sort; };
    is (@seen).join(' '), 'r s', 'in the statements of the body';
}

{
    my class C { my enum G <r s>; method k { my enum G <t u>; G::.keys.sort } };
    is (C.k).join(' '), 't u', 'a nearer enum of the method';
}

{
    my class G { our $x = 1; our @a = 1; our sub f { 1 };
    constant z = 1 };
    my class C { my class G { our $x = 2 } };
    is ($G::x, G::f()).join(' '), '1 1', 'the outer type outside of the class';
}

{
    my class I { my class R { our $x = 1 };
    my class R::A { method m { 5 } };
    my role R::Q { method m { 6 } };
    method k { ($R::x, R::A.m, R::Q.new.m) } };
    is (I.k).join(' '), '1 5 6', 'a my type declared as R::A beside R';
}

{
    class L { class R { };
    class R::A { our $x = 3; our sub f { 4 } };
    method k { ($R::A::x, R::A::f()) } };
    is (L.k).join(' '), '3 4', 'an our type declared as R::A';
}

{
    class M { my class X { };
    class X::Bad is Exception { method message { 'bad' } };
    method k { X::Bad.new.throw } };
    try M.k;
    is $!.message, 'bad', 'an our type declared as X::Bad beside a my type X';
}

{
    class N { my class G { method z { 3 } };
    class G::A is G { };
    method k { G::A.z } };
    is N.k, 3, 'a method of an our type declared as G::A';
}

{
    my class G { };
    my class G::K { method m { 92 } };
    my class C { my class G { }; method k { G::K.m } };
    is C.k, 92, 'a member that only the outer type of the name has';
}

{
    my role R { my class G { our $x = 4; our @a = 1, 2 };
    method k { $G::x = 9; $G::x++; @G::a = 7, 8, 9; ($G::x, @G::a.elems) } };
    my class C does R { };
    is C.k.join(' '), '10 3', 'stores to the type of a role';
}

{
    class O1 { our $x = 1; our sub f { 1 } };
    class P { method k { ($O1::x, O1::f()) };
    has $.a = $O1::x;
    class O1 { our $x = 4; our sub f { 4 } };
    has $.b = $O1::x;
    method j { $O1::x } };
    is (|P.k, P.j, P.new.a, P.new.b).join(' '), '1 4 4 1 4',
        'a variable is the outer type\'s before the declaration, a routine is not';
}

{
    my @s;
    { my role R { my class G { our $x = 1 }; method k { $G::x } }; @s.push((0 but R).k) }; { my role R { my class G { our $x = 2 }; method k { $G::x } }; @s.push((0 but R).k) };
    is @s.join(' '), '1 2', 'roles of one name in two blocks on one line';
}

{
    class Q1 { our sub f { 1 }; constant z = 1 };
    class S { method k { (&Q1::f(), Q1::f(), Q1::z) };
    class Q1 { our sub f { 4 }; constant z = 4 };
    method j { (&Q1::f(), Q1::f(), Q1::z) } };
    is (|S.k, |S.j).join(' '), '1 4 1 4 4 4', 'only a call reaches ahead of the declaration';
}
