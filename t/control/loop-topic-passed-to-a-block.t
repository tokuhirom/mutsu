use Test;

# The `$_` of `for @array` passed to a block without a signature: the block's
# `$_` is the element.

plan 13;

my &seven = { $_ = 7 };
my @l;

@l = 1, 2;
seven($_) for @l;
is-deeply @l, [7, 7], 'statement modifier';
@l = 1, 2;
for @l { seven($_); is $_, 7, 'the loop sees the store' }
is-deeply @l, [7, 7], 'loop with a block';
@l = 1, 2;
for @l { &seven.($_) }
is-deeply @l, [7, 7], '&f.($_)';
@l = 1, 2;
my &up = { .++ };
for @l { up($_) }
is-deeply @l, [2, 3], '.++';
my @s = 'a', 'b';
my &subst = { s/./x/ };
subst($_) for @s;
is-deeply @s, ['x', 'x'], 's///';

{
    my class O {
        has @.l = 1, 2;
        method update(&f) { f($_) for @!l }
    }
    my $o = O.new;
    $o.update({ $_ = 's' });
    is-deeply $o.l, ['s', 's'], 'over an attribute';
}
{
    $_ = 5;
    @l = 1, 2;
    for @l { seven($_) }
    is $_, 5, 'the enclosing $_ keeps its value';
    given 3 { seven($_) for @l; is $_, 3, 'and that of a given' }
}
{
    my &outer = { seven($_) };
    @l = 1, 2;
    outer($_) for @l;
    is-deeply @l, [7, 7], 'handed on by another block';
}
{
    my Int @i = 1, 2;
    my &text = { $_ = 'a' };
    throws-like { text($_) for @i }, X::TypeCheck::Assignment, 'the type of the element';
    is-deeply @i.List, (1, 2), 'which keeps its value';
}
