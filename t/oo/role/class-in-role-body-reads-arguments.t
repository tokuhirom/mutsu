use Test;

# A class in the body of a role reads the role's value parameters (#25839).
# Rakudo has one such class for all compositions of the role, and its methods
# close over the arguments of the last one. What Rakudo 2026.11 answers.

plan 27;

{
    my role P[$n] { my class K { method k { $n } }; method m { K.k }; method t { K } }
    my class A does P[5] { }
    is A.new.m, 5, 'a method of the class';
    is A.new.t.^name, 'P::K', 'its name has no argument of the role';
}
{
    my role P[$n] { my class K { method k { $n } }; method m { K.k }; method t { K } }
    my class A does P[5] { }
    my class B does P[6] { }
    is (A.new.m, B.new.m, A.new.m), (6, 6, 6), 'the arguments of the last composition';
    ok A.new.t =:= B.new.t, 'one class for both';
}
{
    my role P[$n] { my class K { method k { $n } }; method m { K.k } }
    is (1 but P[5]).m, 5, 'mixed into a value';
    is (1 but P[6]).m, 6, '... with another argument';
}
{
    my role P[$n] {
        my class K {
            has $.a = $n + 1;
            multi method k(Int) { $n }
            multi method k(Str) { "s$n" }
            submethod TWEAK { $!a ~= "t$n" }
            method !p { $n }
            method q { self!p }
            method d(:$x = $n) { $x }
            method w($x where * < $n) { $x }
            method b { { $n }() }
            method s { my sub f { $n }; f }
        }
        method m { K.new }
    }
    my class A does P[5] { }
    my $k = A.new.m;
    is $k.a, '6t5', 'the default of an attribute and TWEAK';
    is $k.k(1), 5, 'a multi method';
    is $k.k('a'), 's5', '... and its other candidate';
    is $k.q, 5, 'a private method';
    is $k.d, 5, 'the default of a parameter';
    is $k.w(3), 3, 'a where clause';
    dies-ok { $k.w(9) }, '... that is false';
    is $k.b, 5, 'a block in a method';
    is $k.s, 5, 'a sub in a method';
}
{
    my role P[$n] {
        my class K { my $n = 1; method k { $n }; method p($n) { $n } }
        method m { K.k, K.p(3) }
    }
    my class A does P[5] { }
    is A.new.m, (1, 3), "the class's own variable and parameter hide the role's";
}
{
    my role Outer[$n] {
        my class K { my class L { method l { $n } }; method k { L.l } }
        method m { K.k }
    }
    my class A does Outer[5] { }
    is A.new.m, 5, 'a class in the class';
}
{
    my role P[@n, :$o = 3, *%h] { my class K { method k { @n, $o } }; method m { K.k } }
    my class A does P[[1, 2]] { }
    is-deeply A.new.m, ([1, 2], 3), 'an array and a default';
}
{
    my role P[&f] { my class K { method k { f(2) } }; method m { K.k } }
    my class A does P[* + 1] { }
    is A.new.m, 3, 'code';
}
{
    my role R { method k { 1 } }
    my role P[$n] { my class K does R { method j { $n } }; method m { K.k, K.j } }
    my class A does P[5] { }
    is A.new.m, (1, 5), 'a class that does another role';
}
{
    my role P[$n] { my class K { my sub f { $n }; method k { f } }; method m { K.k } }
    my class A does P[5] { }
    is A.new.m, 5, 'a sub of the class body';
}
{
    my role P[$n] { my grammar G { token TOP { a+ } }; method m { ~G.parse('aa') } }
    my class A does P[2] { }
    is A.new.m, 'aa', 'a grammar in the role';
}
{
    my role P[$n] { my class K { method k { $n } }; method m { K.k } }
    my class A does P[5] { my $n = 9; method n { $n } }
    my $n = 7;
    is A.new.m, 5, 'variables of that name around';
    is A.new.n, 9, "... and in the composing class";
}
# A role with type parameters too: one class for the compositions, whatever the
# number of their arguments.
{
    my role R[::T, $k = 3] {
        my class C { method m { T.^name ~ $k } }
        has $.o = C.new;
        method go { $!o.m }
    }
    my class A does R[Int] { }
    my class B does R[Str, 6] { }
    is B.new.go, 'Str6', 'a type and a value argument';
    is A.new.go, 'Str6', '... which the first composition sees too';
}
{
    my role R[::T] { my class C { method m { T.^name } }; method go { C.m } }
    my class A does R[Int] { }
    my class B does R[Str] { }
    is A.new.go ~ B.new.go, 'StrStr', 'a type argument alone';
}
