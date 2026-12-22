use v6;
use Test;

# https://github.com/tokuhirom/mutsu/issues/23086
# `.?`, `.+` and `.*` on an Array or Hash find the methods of a role that
# `does` composed onto it, as a plain call does.

plan 24;

role Tagged { method tag($x = '') { "tagged$x" } }

{
    my @c = 1, 2;
    @c does Tagged;
    is @c.tag, 'tagged', 'a plain call';
    is @c.?tag, 'tagged', '.? on an Array variable';
    is @c.?tag(3), 'tagged3', '... with an argument';
    is-deeply @c.+tag, ('tagged',), '.+';
    is-deeply @c.*tag, ('tagged',), '.*';
    is-deeply @c.?nope, Nil, '.? of a missing method is still Nil';
    is-deeply @c.*nope, (), '.* of a missing method is still empty';
    dies-ok { @c.+nope }, '.+ of a missing method still dies';
    my $m = 'tag';
    is @c.?"$m"(4), 'tagged4', '.? with a run-time name';
    is-deeply @c.+"$m"(), ('tagged',), '.+ with a run-time name';
    is @c.?elems, 2, 'a built-in method';
    @c.?push(3);
    is-deeply @c.List, (1, 2, 3), 'a built-in mutator reaches the variable';
    is @c.?tag, 'tagged', '... which keeps its role';
    is (@c,).head.?tag, 'tagged', '.? on an expression result';
    sub f(@x) { @x.?tag }
    is f(@c), 'tagged', '.? on a parameter';
    is-deeply f([1]), Nil, '... that a plain Array misses';
}
{
    my %h = a => 1;
    %h does Tagged;
    is %h.?tag, 'tagged', '.? on a Hash variable';
    is-deeply %h.+tag, ('tagged',), '.+ on a Hash variable';
}
{
    my @c = 1, 2;
    @c does role { method elems { 42 } };
    is @c.?elems, 42, "the role's method wins over the built-in one";
}
{
    my @c = 1, 2;
    @c does role { has $.n is rw = 7 };
    is @c.?n, 7, "the role's accessor";
    @c.?n = 9;
    is @c.n, 9, '... is assignable';
}
{
    my @c;
    @c does role { method tag { 'a' } };
    @c does role { method tag { 'b' } };
    is @c.?tag, 'b', 'two roles: .? takes the later one';
    is-deeply @c.+tag, ('b', 'a'), '... and .+ calls both';
}
{
    sub g { 3 }
    &g does Tagged;
    is &g.?tag, 'tagged', '.? on a routine';
}
