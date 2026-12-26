use v6;
use Test;

# `also is Inner` in a lexical class names the type its body declares, whatever
# an outer type is called.

plan 5;

{
    my class A { class B { method m { 1 } }; also is B }
    is A.m, 1, 'a package-scoped inner class';
}
{
    my class A { my class B { method m { 2 } }; also is B }
    is A.m, 2, 'a lexical inner class';
}
{
    my class B { method m { 'outer' } }
    my class A { class B { method m { 'inner' } }; also is B }
    is A.m, 'inner', 'the inner class wins over an outer one of the name';
}
{
    my grammar A { grammar B { token TOP { x } }; also is B }
    is A.parse('x'), 'x', 'a grammar';
}
is EVAL('my class A { class B { method m { 5 } }; also is B }; A.m'), 5, 'in an EVAL';
