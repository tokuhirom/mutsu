use v6;
use Test;

# An operator the program binds to a lexical hides the core operator of the
# name (#23929).

plan 7;

{
    my &infix:<o> = sub ($a, $b) { "mine $a $b" };
    is (1 o 2), 'mine 1 2', 'infix:<o> in a variable';
    sub f { 1 o 2 }
    is f(), 'mine 1 2', '... from a routine';
    my $c = { 5 o 6 };
    is $c(), 'mine 5 6', '... from a closure';
}
is ({ $_ + 1 } o { $_ * 2 })(3), 7, 'the core one outside the block';
{
    my &infix:<+> = sub ($a, $b) { 'plus' };
    is 1 + 2, 'plus', 'infix:<+>';
}
is 1 + 2, 3, '... and outside';
{
    my &prefix:<-> = sub ($a) { 'minus' };
    is -(1 + 1), 'minus', 'prefix:<->';
}
