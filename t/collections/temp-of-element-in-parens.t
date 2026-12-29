use Test;

# `temp (@a[0])` saves the element, as `temp @a[0]` does.

plan 8;

my @a = 3, 1, 2;
{
    temp (@a[0]) = 5;
    is-deeply @a, [5, 1, 2], 'assigned';
}
is-deeply @a, [3, 1, 2], '... and restored';
{
    temp (@a[0]) += 5;
    is-deeply @a, [8, 1, 2], 'a compound assignment';
}
is-deeply @a, [3, 1, 2], '... restored too';

my %h = a => { b => 1 };
{
    temp (%h<a><b>) = 5;
    is %h<a><b>, 5, 'a nested element';
}
is %h<a><b>, 1, '... restored';

# An operand is lowered like any other expression.
sub first-of($) is rw { @a[0] }
{
    temp first-of(@a[0]:exists) = 5;
    is @a[0], 5, 'an adverb inside the call that temp takes';
}
is @a[0], 3, '... restored';
