use v6;
use Test;

# The clauses of a grammar's header come in any order, as those of a class do.

plan 10;

my role R { method r { 'r' } }

{
    my class P is Grammar { method p { 'p' } };
    my grammar G does R is P { token TOP { a } };
    is G.r ~ G.p, 'rp', 'a parent after a role';
    ok G.parse('a'), '... in a grammar that parses';
    nok 'Grammar' eq G.^mro[1].^name, '... without the implicit parent ahead of it';
}
{
    my grammar G does R is rw { has $.x };
    my $g = G.new;
    $g.x = 3;
    is $g.x, 3, 'a trait after a role';
    ok G ~~ Grammar, '... leaves the implicit parent';
}
{
    my class P is Grammar { method x { 1 } };
    my grammar G does R hides P { method x { nextsame } };
    nok G.x.defined, 'hides';
    is G.^mro[1].^name, 'P', '... names a parent';
}
{
    my grammar G is DEPRECATED('new') { };
    ok G ~~ Grammar, 'is DEPRECATED is no parent';
    my grammar H is repr('P6opaque') { };
    is H.REPR, 'P6opaque', 'is repr';
    my class C is DEPRECATED<new one> { };
    is C.^mro.map(*.^name).join(' '), 'C Any Mu', 'is DEPRECATED with words';
}
