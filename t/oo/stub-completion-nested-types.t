use v6;
use Test;

# The types nested in a class whose declaration completes a stub are found.

plan 7;

{
    my class CA {...}
    my class CA { my class C { }; method m { C.new.^name } }
    is CA.new.m, 'CA::C' | 'C', 'my class';
}
{
    my role RA {...}
    my role RA { my class C { method v { 5 } }; method m { C.new.v } }
    is RA.new.m, 5, 'my role';
}
{
    my class CB {...}
    class CB { my class C { method v { 6 } }; method m { C.new.v } }
    is CB.new.m, 6, 'a stub with `my`, a completion without';
}
{
    my grammar G {...}
    my grammar G { my class C { method v { 7 } }; method m { C.new.v } }
    is G.new.m, 7, 'my grammar';
}
role R {
    my class CA {...}
    my class CA { my class C { method v { 8 } }; method m { C.new.v } }
    method go { CA.new.m }
}
my class X does R { }
is X.new.go, 8, 'inside a role';

my class CD {...}
{
    my class CD { method m { 'in' } }
    is CD.m, 'in', 'a class of the same name in an inner block is another';
}
my class CD { method m { 'out' } }
is CD.m, 'out', 'and does not complete the stub';
