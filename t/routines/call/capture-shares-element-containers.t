use Test;

# `.Capture` of an array, a hash or an object shares the containers of the
# elements, the entries and the `is rw` attributes (#24996).
plan 24;

{
    my %h = a => 1;
    my $c = %h.Capture;
    %h<a> = 7;
    is $c<a>, 7, 'a store into the hash shows in its Capture';
    $c<a> = 5;
    is-deeply %h, %(a => 5), '... and the other way';
    $c<a>++;
    is-deeply %h, %(a => 6), '... with an increment';
    .value++ for $c.pairs;
    is-deeply %h, %(a => 7), '... through .pairs';
    %h.Capture<a> = 8;
    is-deeply %h, %(a => 8), '%h.Capture<a> = 8';
}
{
    my @a = 1, 2;
    my $c = @a.Capture;
    @a[0] = 7;
    is $c[0], 7, 'a store into the array shows in its Capture';
    $c[1] = 9;
    is-deeply @a, [7, 9], '... and the other way';
    $_++ for $c.list;
    is-deeply @a, [8, 10], '... through .list';
    @a.Capture[0] = 5;
    is-deeply @a, [5, 10], '@a.Capture[0] = 5';
    @a.push(3);
    is $c.elems, 2, 'a push does not lengthen the Capture';
    is-deeply @a.Capture, \(5, 10, 3), 'it equals a Capture of the values';
}
{
    my sub f($x is rw, $y) { $x = 9 }
    my @a = 1, 2;
    f(|@a.Capture);
    is-deeply @a, [9, 2], 'an is rw parameter is bound to the element';
    my sub g($x is copy, $y) { $x = 0 }
    g(|@a.Capture);
    is-deeply @a, [9, 2], 'an is copy parameter is not';
    my sub h($x, $y) { $x = 0 }
    dies-ok { h(|@a.Capture) }, 'a plain parameter is read-only';
    my ($p, $q) := @a.Capture;
    is $p, 9, 'a signature bind reads it';
    my @b = @a.Capture.list;
    @b[0] = 1;
    is-deeply @a, [9, 2], 'an assignment copies out of it';
}
{
    my Int @a = 1, 2;
    my $c = @a.Capture;
    dies-ok { $c[0] = "x" }, 'the element type is checked';
    is-deeply @a[0], 1, '... and the element kept';
}
{
    my %h is Map = a => 1;
    my $c = %h.Capture;
    dies-ok { $c<a> = 2 }, 'a value of a Map is in no container';
}
{
    my class A { has $.x is rw = 1; has $.y = 2 }
    my $o = A.new;
    my $c = $o.Capture;
    $o.x = 5;
    is $c<x>, 5, 'a store into an is rw attribute shows in the Capture';
    $c<x> = 7;
    is $o.x, 7, '... and the other way';
    dies-ok { $c<y> = 3 }, 'a read-only attribute is a value';
    my class B { has $.x is rw = 1; method x { 9 } }
    is B.new.Capture<x>, 9, 'an accessor of the class is called';
}
{
    my %h{Int} = 1 => 2;
    my $c = %h.Capture;
    %h{1} = 5;
    is-deeply $c, \(|("1" => 5)), 'an object hash';
}
