use v6;
use Test;

plan 22;

# A native container holds the number or the string of an allomorph (<3>).

{
    my int $n; $n = <3>;
    is-deeply $n, 3, 'int $n = <3>';
    my num $f; $f = <5e0>;
    is-deeply $f, 5e0, 'num';
    my str $s; $s = <5>;
    is-deeply $s, "5", 'str';
}
{
    my int $n; my $k;
    ($n, $k) = <3>, <4>;
    is-deeply $n, 3, 'a list assignment';
    is-deeply $k, <4>, '... keeps the allomorph for another variable';
}
{
    my int $n; my $k;
    my &f = { ($n, $k) = <3>, 1 };
    f;
    is-deeply $n, 3, '... in a closure';
}
{
    my int @a;
    @a[0] = <3>;
    is-deeply @a[0], 3, 'an element of a native array';
    @a[1, 2] = <4 5>;
    is-deeply @a[2], 5, '... a slice';
    @a = <6 7>;
    is-deeply @a[1], 7, '... the whole array';
    @a.push(<8>);
    is-deeply @a[2], 8, '... a push';
    @a[*] = <1 2 3>;
    is-deeply @a[0], 1, '... @a[*]';
    (@a[0], @a[1]) = (@a[1], <9>);
    is @a.raku, 'array[int].new(2, 9, 3)', '... elements in a list assignment';
}
{
    my str @s;
    @s[0, 1] = <3 4>;
    is-deeply @s[1], "4", 'a native array of strings';
}
{
    sub i(int $x) { $x }
    sub s(str $x) { $x }
    sub f(num $x) { $x }
    sub c(int $x is copy) { $x }
    sub b(Int $x) { $x }
    is-deeply i(<3>), 3, 'an int parameter';
    is-deeply s(<3>), "3", 'a str parameter';
    is-deeply f(<3e0>), 3e0, 'a num parameter';
    is-deeply c(<3>), 3, 'is copy';
    is-deeply b(<3>), <3>, 'an Int parameter keeps the allomorph';
}
{
    class A { has int $.n is rw; method m { ($!n, my $k) = <3>, 1; $!n } }
    is-deeply A.new.m, 3, 'a native attribute';
}
{
    my int $n;
    $n = 3 but role { method x { 1 } };
    is $n.^name, 'Int', 'a role mixed into the number is left out';
    dies-ok { $n = <3e0> }, 'int takes no Num';
    is $n, 3, '... and keeps its value';
}
