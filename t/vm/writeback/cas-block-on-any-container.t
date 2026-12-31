use Test;

# `cas($container, { ... })` on a container that no variable names.

plan 16;

my class C {
    has $.v is rw = 3;
    has Int $.i is rw = 3;
    has $.w = 4;
    has @.l = 1, 2;
    has %.h = a => 1;
    method step { cas(self.v, { $_ + 1 }); cas($.v, { $_ + 1 }); cas($!v, { $_ + 1 }); $!v }
}

{
    my $o = C.new;
    is cas($o.v, { $_ + 1 }), 4, 'an accessor answers the new value';
    is $o.v, 4, 'and stores it';
    cas $o.v, -> $old { $old * 2 };
    is $o.v, 8, 'a pointy block';
    cas($o.l[0], { $_ + 5 });
    is-deeply $o.l, [6, 2], 'an element of an array accessor';
    cas($o.h<a>, { $_ + 5 });
    is $o.h<a>, 6, 'an element of a hash accessor';
    is $o.step, 11, 'inside a method';
    throws-like { cas($o.i, { "x" }) }, X::TypeCheck::Assignment, 'the type is checked';
    is $o.i, 3, 'and nothing is stored';
    dies-ok { cas($o.w, { 1 }) }, 'a read-only accessor is refused';
    is $o.w, 4, 'and keeps its value';
}
{
    my @a = [1, 2], [3, 4];
    is cas(@a[0][1], { $_ * 10 }), 20, 'a nested element';
    is cas(@a[1;0], { $_ * 10 }), 30, 'a multi-dimensional subscript';
    is-deeply @a, [[1, 20], [30, 4]], 'both are stored';
}
{
    my $r = { a => [1, 2] };
    cas($r<a>[1], { 9 });
    is-deeply $r<a>, [1, 9], 'an element under a scalar';
}
{
    my @l = 1, 2;
    my $calls = 0;
    my sub f { $calls++; @l }
    cas(f()[1], { $_ + 1 });
    is-deeply (@l[1], $calls), (3, 1), 'the target is evaluated once';
}
{
    my @a = [1],;
    await (^4).map: { start { cas(@a[0][0], { $_ + 1 }) for ^50 } };
    is @a[0][0], 201, 'no update is lost between threads';
}
