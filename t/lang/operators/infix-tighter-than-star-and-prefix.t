use Test;

# An infix declared tighter than `*` is looser than a symbolic prefix, and one
# declared around `**` is tighter than it (#23521).
plan 12;

{
    sub infix:<o>($a, $b) is tighter(&infix:<*>) { $a - $b }
    my $i = 2;
    is -2 o 3, -5, 'a negated literal is the left operand';
    is -$i o 3, -5, 'a negated variable too';
    is ?2 o 3, -2, 'and a boolified one';
    is 2 * -2 o 3, -10, 'the infix is tighter than *';
    is -2 o 3 o 4, -9, 'a chain groups to the left';
    is 2 ** 3 o 2, 6, '** is tighter than it';
    is 2 o -3, 5, 'a prefix on the right operand';
}
{
    sub infix:<p>($a, $b) is looser(&infix:<**>) { $a - $b }
    is -2 p 3, 1, 'looser than ** is still tighter than a prefix';
    is 2 ** 3 p 2, 6, 'and looser than **';
}
{
    sub infix:<q>($a, $b) is tighter(&infix:<**>) { $a - $b }
    is -2 q 3, 1, 'tighter than ** is tighter than a prefix';
}
{
    sub infix:<e>($a, $b) is equiv(&infix:<**>) { $a - $b }
    is -2 e 3, 1, 'equal to ** too';
}
{
    sub infix:<o>($a, $b) is tighter(&infix:<+>) { $a - $b }
    is -2 o 3 + 1, -4, 'between + and * as before';
}
