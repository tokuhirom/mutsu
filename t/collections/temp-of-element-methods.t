use v6;
use Test;

# `temp` of the container a built-in method answers, and of a sigilless name.

plan 18;

{
    my @a = 1, 2, 3;
    { temp @a.head = 9; is-deeply @a, [9, 2, 3], '.head' }
    is-deeply @a, [1, 2, 3], '.head is restored';
    { temp @a.skip(1).head = 9; is-deeply @a, [1, 9, 3], 'a chain of methods' }
    is-deeply @a, [1, 2, 3], 'the chain is restored';
    { temp @a.tail += 5; is-deeply @a, [1, 2, 8], 'a compound assignment' }
    is-deeply @a, [1, 2, 3], 'the compound assignment is undone';
}

{
    my %h = a => 1;
    { temp %h.AT-KEY('a') = 9; is-deeply %h, {a => 9}, '.AT-KEY' }
    is-deeply %h, {a => 1}, '.AT-KEY is restored';
    { temp %h.AT-KEY('b') = 9; is-deeply %h, {a => 1, b => 9}, '.AT-KEY of a missing key' }
    nok %h<b>.defined, 'the missing key has no value afterwards';
}

{
    my @b = 1, 2;
    my \a = @b;
    { temp a = 5, 6; is-deeply @b, [5, 6], 'a sigilless name takes a list' }
    is-deeply @b, [1, 2], 'and is restored';
    sub f(\p) { temp p = 7, 8; @b.List }
    is-deeply f(@b), (7, 8), 'a sigilless parameter';
    is-deeply @b, [1, 2], 'and its argument is restored';
}

{
    my $v = 1;
    my $l = ($v, 2);
    { temp $l[0] = 9; is $v, 9, 'an item of a List that is a variable' }
    is $v, 1, 'and the variable is restored';
    my $plain = (1, 2);
    dies-ok { temp $plain[0] = 9 }, 'a plain item of a List has no container';
    is-deeply $plain, (1, 2), 'and stays';
}
