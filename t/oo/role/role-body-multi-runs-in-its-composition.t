use v6;
use Test;

# A role body's routines run in the scope of the composition whose code calls
# them, also when the role is declared in a block (#24437).

plan 22;

{
    my role O {
        my role W { }
        multi sub rr(W $e, $o)   { "c" ~ rr($e, Str) }
        multi sub rr(W $, Str $) { "s" }
        method go { rr(Any but W, Version) }
    }
    my class C does O { }
    is C.go, 'cs', 'a candidate calls its own family';
}

{
    my role O {
        my $v = 3;
        multi sub only($n) { $n ?? $v ~ only($n - 1) !! "z" }
        method o { only(2) }
    }
    my class C does O { }
    is C.o, '33z', 'a lone candidate calls itself';
}

{
    my role O { multi rr($e, $o) { "x" ~ rr($e) }; multi rr($e) { "a" }; method go { rr(1, 2) } }
    my class C does O { }
    is C.go, 'xa', 'the family of one block';
}
{
    my role O { multi rr($e, $o) { "y" ~ rr($e) }; multi rr($e) { "b" }; method go { rr(1, 2) } }
    my class C does O { }
    is C.go, 'yb', 'the family of a same-named role in another block';
}

{
    my role R {
        my $c = 0;
        sub bump($n) { ++$c; $n ?? bump($n - 1) !! $c }
        method m { bump(1) }
        method c { $c }
    }
    my class A does R { }
    my class B does R { }
    is A.m, 2, 'a recursive sub counts in its own composition';
    is B.m, 2, 'and in the other one';
    is A.m, 4, 'the first one goes on where it was';
    is A.c, 4, 'a method reads the same variable';
    is B.c, 2, 'and that of the other composition is its own';
}

{
    my role R {
        my $v = 1;
        sub f($n) { sub h { g() }; h() }
        sub g { $v++ }
        method m { f(1) }
    }
    my class A does R { }
    my class B does R { }
    is (A.m, B.m, A.m).join, '112', 'a sub nested in a role\'s sub';
}

{
    sub h($x) { f($x) }
    sub f($x) { "outer$x" }
    my role R { my $v = 3; multi f(Int $n) { h($v) }; method m { f(0) } }
    my class A does R { }
    is A.m, 'outer3', 'a sub outside the role calls the outer namesake';
}

{
    my role R {
        my $v = 1;
        multi f(Int $n) { $n > 2 ?? $v !! f($n + 1) }
        method m { &f }
    }
    my class A does R { }
    my &f = A.m;
    is f(1), 1, 'called as a value from outside';
}

# The types of the role's body, named by its routines.
{
    my role O {
        my class N { }
        my role W { }
        multi rr(N $e, $o)   { "c" ~ rr($e, Str) }
        multi rr(N $, Str $) { "s" }
        sub t(N $x, :$k)     { 1 }
        sub u($x)            { my N $y = $x; 2 }
        method go { rr(N.new but W, Version) }
        method t  { t(N.new but W) }
        method u  { u(N.new but W) }
        method no { my $five = 5; t($five) }
    }
    my class C does O { }
    is C.go, 'cs', 'a candidate typed by a class of the role\'s body';
    is C.t, 1, 'a sub typed by it takes a mixed-in instance';
    is C.u, 2, 'so does a variable';
    dies-ok { C.no }, 'and another type is refused';
}

# A sub nested in a role's method reaches the role body of its own composition.
{
    my role R {
        my $v = 1;
        sub g { $v++ }
        method plain { my sub h { g() }; h() }
        method named { my sub h(:$x) { g() }; h(:x) }
        method slurpy { my sub h(*%x) { g() }; h(:x) }
        method frame { my sub h { my $frame = callframe; g() }; h() }
        method deep { my sub h { my sub i { g() }; i() }; h() }
        method mapped { (^2).map({ my sub h { g() }; h() }).join }
    }
    for <plain named slurpy frame deep> -> $name {
        my class A does R { }
        my class B does R { }
        my $before = A."$name"();
        B."$name"() for ^3;
        is A."$name"(), $before + 1, "a sub nested in a role's method: $name";
    }
    my class A does R { }
    my class B does R { }
    is (A.mapped, B.mapped, A.mapped).join(' '), '12 12 34', '... and in a block of it';
}
