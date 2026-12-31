use Test;

# What a parenthesized `temp` or `let` saves is computed once, though the
# statement both saves it and assigns to it.

plan 32;

my class P { has $.x is rw = 1 }

{
    my @o = 1, 2, 3;
    my $i = 0;
    {
        (temp @o[$i++]) = 7;
        is $i, 1, '(temp @o[$i++]) = 7 computes the subscript once';
        is-deeply @o, [7, 2, 3], '... and changes that element';
    }
    is-deeply @o, [1, 2, 3], '... which is restored';
}

{
    my @o = 1, 2, 3;
    my $i = 0;
    {
        (temp @o[$i++]) += 7;
        temp @o[$i++] += 7;
        is-deeply @o, [8, 9, 3], 'a compound assignment, with and without parentheses';
    }
    is-deeply @o, [1, 2, 3], '... both restored';
}

{
    my @o = 1, 2, 3;
    my $i = 0;
    {
        is (temp @o[$i++])++, 1, '(temp @o[$i++])++ answers the old value';
        is ++(temp @o[$i++]), 3, '++(temp @o[$i++]) answers the new one';
        is-deeply @o, [2, 3, 3], '... and each steps one element';
    }
    is-deeply @o, [1, 2, 3], '... both restored';
}

{
    my @o = [1, 2], [3, 4];
    my $i = 0;
    {
        (temp @o[$i++][$i++]) = 5;
        is $i, 2, 'nested subscripts are computed once';
        is-deeply @o, [[1, 5], [3, 4]], '... from left to right';
    }
    is-deeply @o, [[1, 2], [3, 4]], '... and restored';
}

{
    my %h = a => { b => 1 };
    my $calls = 0;
    sub key { $calls++; 'b' }
    {
        (temp %h<a>{key()}) = 5;
        is $calls, 1, 'the key of a nested hash is computed once';
        is %h<a><b>, 5, '... and assigned';
    }
    is %h<a><b>, 1, '... and restored';
}

{
    my @o = P.new, P.new, P.new;
    my $i = 0;
    {
        (temp @o[$i++].x)++;
        (temp @o[$i++].x) = 5;
        temp @o[$i++].x += 5;
        is $i, 3, 'the invocant of an accessor is computed once';
        is @o.map(*.x).join(' '), '2 5 6', '... by ++, = and +=';
    }
    is @o.map(*.x).join(' '), '1 1 1', '... and restored';
}

{
    my $calls = 0;
    my $p = P.new;
    sub get { $calls++; $p }
    {
        is (temp get().x)++, 1, '(temp get().x)++';
        is $calls, 1, '... calls get once';
        is $p.x, 2, '... and steps the attribute';
    }
    is $p.x, 1, '... which is restored';
}

{
    my @o = 1, 2, 3;
    my $i = 0;
    {
        ((temp @o[$i++]), my $y) = 8, 9;
        is-deeply @o, [8, 2, 3], 'a temp element in a list assignment is computed once';
    }
    is-deeply @o, [1, 2, 3], '... and restored';
}

{
    my @o = 1, 2, 3;
    my $i = 0;
    {
        (temp @o[$i++]) .= succ;
        temp @o[$i++] .= succ;
        (temp @o[*-1])++;
        is-deeply @o, [2, 3, 4], '.= and a WhateverCode subscript';
    }
    is-deeply @o, [1, 2, 3], '... all restored';
}

{
    my $calls = 0;
    my $p = P.new;
    sub get { $calls++; $p }
    {
        temp get().x += 5;
        is $p.x, 6, 'temp get().x += 5';
        (temp get().x) ~= 'z';
        is $p.x, '6z', '(temp get().x) ~= "z"';
        is $calls, 2, '... each calls get once';
    }
    is $p.x, 1, '... and both are restored';
}

{
    my class H { has %.h = a => 1 }
    my $calls = 0;
    my $o = H.new;
    sub hash { $calls++; $o }
    {
        (temp hash().h<a>) = 5;
        is "$calls $o.h()<a>", '1 5', 'an element of what an accessor of a call answers';
    }
    is $o.h<a>, 1, '... is restored';
}
