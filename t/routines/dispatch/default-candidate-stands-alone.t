use v6;
use Test;

# `is default` decides between candidates that tie, and the chosen one stands
# alone: `nextsame` and its kin go past the others.

plan 21;

{
    multi f(Int $n) is default { nextsame }
    multi f(Int $n) { 2 }
    is-deeply f(3), Nil, 'nothing left after the default';
}
{
    multi f(Any $n) is default { nextsame }
    multi f($n) { 2 }
    is-deeply f(3), Nil, 'an untyped parameter ties with Any';
}
{
    multi f(Int $n) is default { callsame() ~ 'd' }
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    is f(3), '9d', 'callsame reaches the wider candidate';
}
{
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    multi f(Int $n) is default { nextcallee()($n) }
    is f(3), 9, 'nextcallee, the default declared last';
}
{
    multi f(Int $n) is default { callwith('a') }
    multi f(Int $n) { 2 }
    multi f(Any $n) { $n }
    is f(3), 'a', 'callwith';
}
{
    multi f(Int $n where * > 1) { nextsame }
    multi f(Int $n) is default { nextsame }
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    is f(3), 9, 'also when the chain comes from a narrower candidate';
}
{
    multi f(Int $n where * > 1) is default { nextsame }
    multi f(Int $n where * > 2) { 3 }
    multi f(Int $n) { 2 }
    is f(3), 3, 'candidates with conditions are tried one by one';
}
{
    multi f(Int $n) is default { nextsame }
    multi f(Int $n, :$x) { 2 }
    is f(3), 2, 'and so is one with a named parameter';
}
{
    proto f($) { 'p' ~ {*} }
    multi f(Int $n) is default { nextsame }
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    is f(3), 'p9', 'with a proto of its own';
}
{
    multi f(Int $n) is default { nextsame }
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    is &f.candidates.elems, 3, 'the family keeps its candidates';
    is &f(3), 9, 'called as a value';
}

{
    my class A {
        multi method f(Int $n) is default { nextsame }
        multi method f(Int $n) { 2 }
        multi method f(Any $n) { 9 }
        multi method g(Int $n) is default { nextsame }
        multi method g(Int $n) { 2 }
    }
    my class B is A {
        multi method f(Int $n) is default { nextsame }
        multi method f(Int $n) { 3 }
    }
    is A.f(3), 9, 'a method';
    is-deeply A.g(3), Nil, 'a method with nothing left';
    is B.f(3), 9, 'a class and its parent';
}

# What makes a tie.
{
    multi f(Int:D $n) is default { nextsame }
    multi f(Int $n) { 2 }
    multi f($n) { 3 }
    is f(1), 3, 'a :D does not tell two types apart';
    is f(Int), 2, 'but a default that refuses the call decides nothing';
}
{
    multi f(Int $a, $b?) is default { nextsame }
    multi f(Int $a, $b?) { 2 }
    multi f($a) { 3 }
    is f(1), 3, 'optional parameters';
}
{
    multi f(*@a) is default { nextsame }
    multi f(*@a) { 2 }
    is-deeply f(1), Nil, 'slurpy ones';
}
{
    multi f(Int $n, *%h) is default { nextsame }
    multi f(Int $n) { 2 }
    multi f(Any $n) { 9 }
    is f(3), 9, 'a *%h is no condition';
}
{
    multi f(Int() $a) is default { nextsame }
    multi f(Int() $a) { 2 }
    is-deeply f(1), Nil, 'coercions';
}
{
    my class A {
        multi method f(Int:D $a) is default { nextsame }
        multi method f(Int $a) { 2 }
        multi method f($a) { 3 }
    }
    is (A.f(1), A.f(Int)).join(' '), '3 2', 'the same for methods';
}
