use v6;
use Test;

# `callwith` and `nextwith` go on with the candidates after the running one.
# A narrower candidate that the first arguments did not match stays passed
# over, even when the new arguments would match it.

plan 11;

{
    my multi f(0)  { 'zero' }
    my multi f($v) { callwith(0) }
    is-deeply f(1), Nil, 'callwith does not go back to a narrower candidate';
    is f(0), 'zero', 'which a call of its own still reaches';
}
{
    my multi f(0)  { 'zero' }
    my multi f($v) { nextwith(0) }
    is-deeply f(1), Nil, 'nextwith neither';
}
{
    my multi f(Int)    { 'int' }
    my multi f(Any $v) { callwith(0) }
    is-deeply f('a'), Nil, 'a narrower type is passed over too';
}
{
    my multi f($v) { callwith(0) }
    my multi f(0)  { 'zero' }
    is-deeply f(1), Nil, 'whatever the order of the declarations';
}
{
    my multi f($v where * < 5) { 'small' }
    my multi f($v)             { callwith(0) }
    is-deeply f(9), Nil, 'and with a where clause';
}
{
    my multi f(Int $v) { callwith('a') }
    my multi f(Any $v) { "any $v" }
    is f(1), 'any a', 'the wider candidate gets the new arguments';
}
{
    my class A {
        multi method f(0)  { 'zero' }
        multi method f($v) { callwith(0) }
    }
    is-deeply A.f(1), Nil, 'the same for methods';
    is A.f(0), 'zero', 'called directly';
}
{
    my class B { method f($) { 'B' } }
    my class A is B {
        multi method f(0)  { 'zero' }
        multi method f($v) { callwith(0) }
    }
    is A.f(1), 'B', 'the parent class comes after the class candidates';
    is A.f(0), 'zero', 'and not before them';
}
