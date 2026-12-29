use Test;

# An element that does not exist yet, under a declared element type: the
# containers on the way to it are made of their own types by the first store.

plan 24;

{
    my Array[Int] $x;
    my $y := $x[1];
    is-deeply $x, Array[Int], 'binding an element makes no Array';
    is-deeply $y, Int, '... and it reads as the element type';
    $y = 4;
    is-deeply $x, Array[Int].new(Int, 4), 'the store makes the declared Array';
}
{
    my Array $x;
    my $y := $x[1];
    $y = 1;
    is-deeply $x, [Any, 1], 'an Array variable bound by element';
    my Hash $h;
    my $z := $h<a>;
    $z = 1;
    is-deeply $h, {a => 1}, 'a Hash variable bound by element';
    my Any $any;
    my $w := $any<a>;
    $w = 1;
    is-deeply $any, {a => 1}, 'a variable declared Any';
}
{
    my Array $x;
    my $l = ($x[1], 2);
    $l[0] = 1;
    is-deeply $x, [Any, 1], 'listed';
    my Array[Int] $y;
    sub f($p is rw) { $p = 4 }
    f($y[1]);
    is-deeply $y, Array[Int].new(Int, 4), 'passed to an `is rw` parameter';
    my Array[Int] $z;
    $_ = 5 for $z[0];
    is-deeply $z, Array[Int].new(5), 'the topic of a loop';
}
{
    my Array $x;
    my &c = { my $y := $x[1]; $y = 3 };
    c();
    is-deeply $x, [Any, 3], 'bound in a closure';
    my Array[Int] $z;
    my &d = { $_ = 3 for $z[0] };
    d();
    is-deeply $z, Array[Int].new(3), 'the topic of a loop in a closure';
}
{
    my Array of Int @a;
    my $y := @a[0][0];
    is-deeply $y, Int, 'two levels down: the inner element type';
    $y = 4;
    is-deeply @a[0], Array[Int].new(4), '... and the inner Array has it';
    my Array of Int @b;
    my $l = (@b[0][0], 1);
    $l[0] = 4;
    is-deeply @b[0], Array[Int].new(4), '... also through a list';
    throws-like { $l[0] = 'q' }, X::TypeCheck::Assignment, 'which refuses another type';
    is-deeply @b[0], Array[Int].new(4), '... and stays';
}
{
    my Int @a;
    my $y := @a[1];
    $y = Nil;
    is-deeply @a, Array[Int].new(Int, Int), 'Nil stores the element type';
    my @d is default(7);
    my $z := @d[1];
    $z = Nil;
    is @d[1], 7, 'Nil stores the declared default';
    my $l = (@d[3], 1);
    $l[0] = Nil;
    is @d.elems, 4, 'Nil through a list creates the element';
    is @d[3], 7, '... holding the default';
}
{
    my @a;
    my $l = (@a[0], @a[1]);
    $l[0] = 4;
    $l[0] = 5;
    is-deeply @a, [5], 'a second store through the list';
    @a[0] = 6;
    is $l[0], 6, '... which reads the element';
}
{
    my Int @a = 1, 2;
    my Array[Int] $x = Array[Int].new(1);
    my $y := $x[0];
    throws-like { $y = 'q' }, X::TypeCheck::Assignment,
        message => /'in assignment'/, 'an Array without a name is not named';
    my $z := @a[0];
    throws-like { $z = 'q' }, X::TypeCheck::Assignment,
        message => /'@a'/, 'one with a name is';
}
