use v6;
use Test;

# What a store into an attribute that holds, or is bound to, an Array or a
# Hash leaves there: the containers of the elements it is given, values of the
# container's own element type, and the container's default for a `Nil`.

plan 32;

class O {
    has $.x is rw;
    has @.l is rw = 1, 2;
    has %.h is rw;
    method bind-l(\q) { @!l := q }
    method bind-h(\q) { %!h := q }
    method set-l(*@v) { @!l = @v }
    method set-h(*@v) { %!h = @v }
    method rl() is rw { @!l }
    method rh() is rw { %!h }
}

# The containers of the elements.
{
    my $o = O.new;
    my @a = 1, 2, 3;
    $o.x = @a[0, 1];
    @a[1] = 9;
    is $o.x.List.raku, '(1, 9)', 'a slice stored by an accessor keeps the containers';
}
{
    my $o = O.new;
    my $s = $o.l.Slip;
    $o.l[1] = 3;
    is $s.List.raku, '(1, 3)', '.Slip of an accessor keeps the containers';
}
{
    my $o = O.new;
    $o.x = $o.l.Slip;
    $o.l[1] = 3;
    is $o.x.List.raku, '(1, 3)', '... stored by an accessor';
    my @h;
    @h[0] = $o.l.Slip;
    $o.l[0] = 4;
    is @h[0].List.raku, '(4, 3)', '... stored in an element';
}
{
    my $x = 1;
    my $o = O.new;
    $o.rh = c => $x;
    $x = 2;
    is $o.h<c>, 1, 'an entry stored through an rw method is a copy';
    $o.rl = $x, 3;
    $x = 5;
    is-deeply $o.l, [2, 3], 'so is an element';
}

# The type of the container an attribute is bound to.
{
    my Int @i = 1, 2;
    my $o = O.new;
    $o.bind-l(@i);
    throws-like { $o.set-l(1, 'a') }, X::TypeCheck::Assignment, 'a private store checks the bound Array';
    is-deeply @i.List, (1, 2), '... which keeps its elements';
    throws-like { $o.l = 1, 'a' }, X::TypeCheck::Assignment, 'so does an accessor store';
    is-deeply @i.List, (1, 2), '... which keeps its elements';
    throws-like { $o.rl = 1, 'a' }, X::TypeCheck::Assignment, 'so does an rw method store';
    is-deeply @i.List, (1, 2), '... which keeps its elements';
    $o.set-l(3, 4);
    is-deeply @i.List, (3, 4), 'values of the type are stored in it';
    is @i.of.raku, 'Int', '... and it keeps its type';
    $o.l = 5, 6;
    is-deeply @i.List, (5, 6), '... by the accessor too';
    is @i.of.raku, 'Int', '... and it keeps its type';
}
{
    my Int %i = a => 1;
    my $o = O.new;
    $o.bind-h(%i);
    throws-like { $o.set-h('b', 'x') }, X::TypeCheck::Assignment, 'a private store checks the bound Hash';
    throws-like { $o.h = b => 'x' }, X::TypeCheck::Assignment, 'so does an accessor store';
    is %i<a>, 1, '... which keeps its entries';
    $o.h = b => 2;
    is-deeply %i.keys.List, ('b',), 'values of the type are stored in it';
    is %i<b>, 2, '... with their values';
}
{
    my $o = O.new;
    $o.set-l(1, 'a');
    is-deeply $o.l, [1, 'a'], 'an attribute bound to nothing takes any value';
    my Int @i = 1, 2;
    $o.set-l(@i);
    $o.set-l('b');
    is-deeply $o.l, ['b'], '... also after it was assigned a typed Array';
}

# The default of the container.
{
    my %h is default(4);
    sub f() is raw { %h }
    f() = a => Nil;
    is %h<a>, 4, 'a Nil value becomes the default of the Hash';
    f() = 'b', Nil, 'c', 1;
    is %h<b>, 4, '... in a list of keys and values';
    is %h<c>, 1, '... next to other values';
}
{
    my @a is default(4);
    sub g() is raw { @a }
    g() = Nil, 1;
    is-deeply @a.List, (4, 1), 'a Nil becomes the default of the Array';
}
{
    my class D { has @.m is default(4); method rm() is rw { @!m } }
    my $o = D.new;
    $o.rm = 1, Nil;
    is-deeply $o.m.List, (1, 4), '... and that of an attribute';
}

# A `my` of a loop parameter's name is the parameter.
{
    my @a = 1, 2;
    EVAL q[no worries; for @a <-> $e { my $e = 5 }];
    is-deeply @a, [5, 5], 'my $e = 5 writes the element of a <-> loop';
    EVAL q[no worries; for @a <-> $e, $f { my $f = 6 }];
    is-deeply @a, [5, 6], '... with two parameters';
    EVAL q[for @a <-> $e { if 1 { my $e = 7 } }];
    is-deeply @a, [5, 6], '... but not in a block of its own';
    EVAL q[for @a <-> $e { $e := 8 }];
    is-deeply @a, [5, 6], 'a <-> parameter may be bound again';
}
