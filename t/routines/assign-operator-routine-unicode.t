use Test;

plan 7;

# The assignment operators with a Unicode name assign, called as routines too.
{
    my $a = 6;
    is infix:<×=>($a, 3), 18, 'infix:<×=> gives the product';
    is $a, 18, 'and assigns it';
    is infix:<÷=>($a, 2), 9, 'infix:<÷=>';
    is $a, 9, 'and assigns it';
    infix:<−=>($a, 1);
    is $a, 8, 'infix:<−=>';
    &infix:<×=>($a, 2);
    is $a, 16, '&infix:<×=>';
}
is EVAL('my sub infix:<×>($x, $y) { "$x by $y" }; my $a = 2; $a ×= 3; $a'), '2 by 3',
    'an operator of the program is used under its ×=';
