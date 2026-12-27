use Test;

# `constant z` and `constant $z` are two names.

plan 15;

constant z = 5;
constant $z = 4;
is z, 5, 'the sigilless constant beside one with a sigil';
is $z, 4, 'the one with a sigil';

constant y = 5;
{
    my constant $y = 4;
    is y, 5, 'the outer sigilless constant in a block with its own $y';
    is $y, 4, 'the $y of the block';
}
is y, 5, 'the sigilless constant after the block';

sub f {
    my constant w = 5;
    {
        my constant $w = 4;
        return w, $w;
    }
}
is-deeply f(), (5, 4), 'both in a routine';

constant $v = 4;
{
    constant v = 5;
    is v, 5, 'a sigilless constant in a block beside an outer $v';
    is $v, 4, 'the outer $v there';
}

constant u = 5;
my $u = 4;
is u, 5, 'a sigilless constant beside a variable';
is u + 1, 6, 'in an expression that is folded';

constant $adverb = 'x';
my $named:foo«$adverb» = 3;
is $named:foo<x>, 3, 'a constant with a sigil names an adverb';

my $t;
constant t = 5;
BEGIN $t = t + 1;
is $t, 6, 'a BEGIN stores into a variable beside the constant of its name';
is t, 5, 'which stays itself';

constant m = 3 for 1, 2;
is m, 3, 'a constant under for';

class K { constant n = 4 given 1; method k { n } }
is K.k, 4, 'a constant under given in a class body';
