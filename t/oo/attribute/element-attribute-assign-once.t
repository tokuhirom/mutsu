use Test;

plan 24;

# `@a[i].attr = v` changes the object in the element. Its subscript is
# evaluated once, and the element is stored only when the method left another
# value in it.

class P { has $.x is rw; has $.y is rw = 0 }

sub trio { my @a = P.new(x => 1), P.new(x => 2), P.new(x => 3); @a }

{
    my @a = trio;
    my $i = 0;
    @a[$i++].x = 5;
    is $i, 1, 'the subscript of an array element runs once';
    is @a.map(*.x).join(','), '5,2,3', 'only that object changed';
    nok @a[0] === @a[1], 'the next element keeps its own object';
}
{
    my %h = a => P.new(x => 1), b => P.new(x => 2);
    my @k = <a b>;
    my $j = 0;
    %h{@k[$j++]}.x = 5;
    is $j, 1, 'the subscript of a hash element runs once';
    is %h<a>.x ~ %h<b>.x, '52', 'only that value changed';
}
{
    my @b = [trio],;
    my $i = 0;
    @b[0][$i++].x = 7;
    is $i, 1, 'the last subscript of a chain runs once';
    is @b[0].map(*.x).join(','), '7,2,3', 'only that object changed in the inner array';
}
{
    my @a = trio;
    is (@a[1].x = 9), 9, 'the assignment answers the value';
    @a[2].x = 5;
    is @a[2].x, 5, 'and stores it';
    @a[0].x = @a[1].x = 6;
    is @a.map(*.x).join(','), '6,6,5', 'a chain of two assignments';
}
{
    my @a = trio;
    my $before = @a[1];
    @a[1].x = 8;
    ok $before === @a[1], 'the element still holds the same object';
    is $before.x, 8, 'which the other name sees changed';
}
{
    my @a = trio;
    sub set($i, $v) { @a[$i].x = $v; @a[$i].y = $v + 1; Nil }
    set($_, $_ * 10) for ^3;
    is @a.map({ .x ~ '/' ~ .y }).join(','), '0/1,10/11,20/21', 'from a nested sub, two attributes';
}
{
    my @a = trio;
    my $l := @a.List;
    $l[0].x = 11;
    is @a[0].x, 11, 'an element of an immutable list';
    my constant C = (P.new(x => 1), P.new(x => 2));
    lives-ok { C[1].x = 3 }, 'and of a constant list';
    is C[1].x, 3, 'which changes the object';
}
{
    class Ro { has $.r = 1 }
    my @a = Ro.new, Ro.new;
    dies-ok { @a[0].r = 2 }, 'a read-only accessor refuses';
    is @a[0].r, 1, 'and nothing changed';
}
{
    class M { has $!v = 1; method v is rw { $!v } }
    my @a = M.new, M.new;
    @a[1].v = 5;
    is @a[1].v ~ @a[0].v, '51', 'a method that answers the attribute';
}
{
    class T { has Int $.n is rw }
    my @a = T.new(n => 1),;
    dies-ok { @a[0].n = 'x' }, 'the type of the attribute is checked';
    is @a[0].n, 1, 'and the old value stays';
}
{
    my @a;
    dies-ok { @a[2].x = 1 }, 'an element that is not there has no such method';
    is @a.elems, 0, 'and is not made';
    my @p = (a => 1).Pair, ;
    my $v = 1;
    @p[0] = a => $v;
    @p[0].value = 4;
    is $v, 4, 'the value of a Pair';
}
