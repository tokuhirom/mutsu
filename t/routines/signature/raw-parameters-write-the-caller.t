use Test;

# A raw slurpy parameter, `take-rw`, an item of a List and a named `is raw`
# parameter hand on the caller's container, one of an element that does not
# exist yet included (#25451).

plan 27;

{
    my $v = 5;
    { sub f(+a) { a[0] = 9 }; f($v, 1) }
    is $v, 9, '+a of a sub declared in a block';
}
{
    my $v = 5;
    { my $w = 0; sub f(+a) { a[0] = 9 }; f($v, 1); is $v, 9, '... read inside the block' }
}
{
    my $v = 5;
    sub f(**@a is raw) { @a[0] = 9 }
    f($v, 1);
    is $v, 9, '**@a is raw';
    f((my %h)<x>, 1);
    my %g;
    f(%g<x>, 1);
    is-deeply %g, %(x => 9), '**@a is raw creates a missing element';
    my ($a, $b) = 1, 2;
    sub swap(**@a is raw) { (@a[0], @a[1]) = @a[1], @a[0] }
    swap($a, $b);
    is "$a $b", '2 1', '... and swaps two variables';
}
{
    my $v = 5;
    sub f(**@a) { @a[0] = 9 }
    f($v, 1);
    is $v, 5, 'a plain **@a copies';
}

class C { has $.x is rw = 1; method own { gather { take-rw $!x } }; method pub { gather { take-rw $.x } } }
{
    my $o = C.new;
    $_ = 9 for gather { take-rw $o.x };
    is $o.x, 9, 'take-rw of an accessor';
    $_ = 8 for $o.own;
    is $o.x, 8, 'take-rw of an attribute';
    $_ = 7 for $o.pub;
    is $o.x, 7, 'take-rw $.x';
}
{
    my ($v, $w) = 1, 2;
    $_ = 9 for gather { take-rw ($v) };
    is $v, 9, 'take-rw of a parenthesized variable';
    $_ = 9 for gather { take-rw (1 ?? $w !! 3) };
    is $w, 9, 'take-rw of a conditional';
}
{
    my %v;
    $_ = 9 for gather { take-rw %v<z> };
    is-deeply %v, %(z => 9), 'take-rw of a missing Hash element';
    my @v = 1, 2;
    $_ = 9 for gather { take-rw @v[2] };
    is-deeply @v, [1, 2, 9], 'take-rw of a missing Array element';
}
{
    my %v;
    (%v<a>,).map({ $_ = 9 }).sink;
    is-deeply %v, %(a => 9), 'an item of a List is a missing element: map';
    (%v<b>,)[0] = 9;
    is-deeply %v, %(a => 9, b => 9), '... a subscript';
    (%v<c>, 1).first = 9;
    is-deeply %v, %(a => 9, b => 9, c => 9), '... first';
    my @copy = (%v<d>, 1);
    is %v.elems, 3, '... and only a write creates it';
    is-deeply (%v<d>, 1).raku, '(Any, 1)', '... a read sees Any';
}
{
    my %v;
    sub f(:$x is raw) { $x = 9 }
    f(x => %v<z>);
    is-deeply %v, %(z => 9), 'a named raw parameter and a missing element';
    sub g(:$x is raw) { $x }
    g(x => %v<y>);
    is %v.elems, 1, '... which a read does not create';
}
{
    my $o = C.new;
    sub infix:<foo>($a is rw, $b) { $a = $b }
    $o.x foo 9;
    is $o.x, 9, 'an accessor as an operand of an operator with an `is rw` parameter';
    multi infix:<bar>($a, $b is rw) { $b = $a }
    5 bar $o.x;
    is $o.x, 5, '... on the right';
    my @a = 1, 2;
    @a[1] foo 7;
    is-deeply @a, [1, 7], '... an element';
    sub infix:<baz>($a, $b) { "$a-$b" }
    is ($o.x baz $o.x), '5-5', '... and a read-only parameter takes the value';
}
{
    my @s = [1, 2], [3, 4];
    my $i = 1;
    $_ = 9 for gather { take-rw @s[$i - 1][0] // 5 };
    is-deeply @s, [[9, 2], [3, 4]], 'a computed subscript in front of //';
    my $n = 0;
    sub next-index { $n++; 1 }
    sub set($x is rw) { $x = 8 }
    set(@s[next-index][next-index] // 5);
    is-deeply @s, [[9, 2], [3, 8]], '... as an `is rw` argument';
    is $n, 2, '... each subscript is evaluated once';
}
