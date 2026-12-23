use v6;
use Test;

plan 21;

# Issue #23326: a `&` variable is a target of a list assignment like a `$` one.

{
    my &f;
    my $x;
    (&f, $x) = { 5 }, 6;
    is f(), 5, 'an unset &f takes the first value';
    is $x, 6, '... and $x the second';
}
{
    my &f = { 1 };
    (&f, my $x) = { 5 }, 6;
    is f(), 5, 'a set &f is replaced';
    is $x, 6, '... beside a declaration';
}
{
    my &f = { 1 };
    my &g = { 2 };
    (&f, &g) = &g, &f;
    is f(), 2, 'a swap: &f';
    is g(), 1, 'a swap: &g';
}
{
    my &f;
    (&f,) = { 5 },;
    is f(), 5, 'a list of one target';
}
{
    my (&f, @a, $x);
    ($x, &f, @a) = 1, { 5 }, 2, 3;
    is f(), 5, 'between a scalar and an array';
    is-deeply @a, [2, 3], '... the array takes the rest';
}
{
    my &f;
    (*, &f) = 1, { 5 };
    is f(), 5, 'after a Whatever';
}
{
    my $x;
    (my &f, $x) = { 5 }, 6;
    is f(), 5, 'a declaration in the list';
    is $x, 6, '... and the variable after it';
}
{
    my &f = { 1 };
    my $x;
    my @r = ((&f, $x) = { 5 }, 6);
    is @r.elems, 2, 'the result is the list of targets';
    is @r[0](), 5, '... with the new code';
}
{
    my &f = { 1 };
    my $x = 1;
    (&f, $x) = { 5 };
    is f(), 5, 'too few values: &f';
    nok $x.defined, 'too few values: $x';
    ($x, &f) = 7;
    nok &f.defined, 'too few values reset &f';
}
{
    my &f;
    my $x;
    throws-like { (&f, $x) = 5, 6 }, X::TypeCheck::Assignment, 'a value that is no Callable';
    sub inner { (&f, $x) = { 8 }, 9 }
    inner();
    is f(), 8, 'a captured &f';
    is $x, 9, 'a captured $x';
}
{
    my $x;
    sub named { 1 }
    dies-ok { (&named, $x) = { 5 }, 6 }, 'a declared sub is no variable';
}
