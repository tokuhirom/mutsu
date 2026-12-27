use v6;
use Test;

# A consumer that wants values reads what `take-rw` handed over at once, before
# the gather writes the variable again.

plan 8;

{
    my @s = gather { my $x = 1; take-rw $x; $x = 5; take-rw $x; $x = 6 };
    is @s, (1, 5), 'an array';
}
{
    my @a = 1, 2, 3;
    my @s = gather for @a { take-rw $_; $_ = 0 };
    is @s, (1, 2, 3), 'an array, from a loop';
    is @a, (0, 0, 0), 'which writes its source';
}
{
    my @a = 1, 2, 3;
    is (gather for @a { take-rw $_; $_ = 0 }).join(','), '1,2,3', '.join';
    @a = 1, 2, 3;
    is (gather for @a { take-rw $_; $_ = 0 }).sum, 6, '.sum';
}
{
    my @a = 1, 2, 3;
    $_++ for gather { take-rw $_ for @a };
    is @a, (2, 3, 4), 'a loop still gets the containers';
    my $slip = slip(1, 2);
    my @s = gather { take-rw $slip };
    is @s, (1, 2), 'a Slip in a variable is slipped';
    my $list = (1, 2);
    @s = gather { take-rw $list; take 3 };
    is-deeply @s, [$(1, 2), 3], 'so is a List';
}
