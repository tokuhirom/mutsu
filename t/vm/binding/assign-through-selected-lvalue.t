use Test;

plan 11;

# `(COND ?? A !! B) = ...` assigns to what the taken branch answers.
{
    my @a = 1, 2;
    my @b = 3, 4;
    sub l($i) is rw { $i ?? @a !! @b }
    (1 ?? l(1) !! 3) = 5, 6;
    is @a, [5, 6], 'a call in the taken branch of a ternary is assigned through';
    (0 ?? 3 !! l(0)) = 7, 8;
    is @b, [7, 8], '... and in the else branch';
}
{
    my $x = 1;
    sub l() is rw { $x }
    (1 ?? l() !! 3) = 5;
    is $x, 5, 'a call that answers a scalar';
}
{
    my %h;
    sub l() is rw { %h }
    (1 ?? l() !! 3) = a => 1;
    is-deeply %h, {a => 1}, 'a call that answers a hash';
}
{
    my class C { has @.a is rw }
    my $c = C.new;
    (1 ?? $c.a !! 3) = 5, 6;
    is $c.a, [5, 6], 'an accessor in a branch';
}

# A range subscript with ends that are not Ints names the positions it reads.
{
    my @a = 1, 2, 3;
    @a[1.2..2.5] = 8, 9;
    is @a, [1, 8, 9], 'a Rat range as an assigned subscript';
}
{
    my @a = 1, 2, 3;
    @a[1.2..*] = 8, 9;
    is @a, [1, 8, 9], '... without an end';
}
{
    my @a = 1, 2, 3;
    @a[1e0..2e0] = 8, 9;
    is @a, [1, 8, 9], 'a Num range';
}
{
    my @a = 1, 2, 3;
    @a[0.5..^2] = 8, 9;
    is @a, [8, 9, 3], 'an excluded end';
}
{
    my @a = 1, 2, 3;
    my \r = 1.2..2.5;
    @a[r] = 8, 9;
    is @a, [1, 8, 9], 'a Rat range in a sigilless variable';
}
{
    my %h;
    %h<a>[1.2..2.5] = 8, 9;
    is %h<a>[1, 2], (8, 9), 'a Rat range below a hash element';
}
