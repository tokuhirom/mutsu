use Test;

# A routine made by `.assuming` passes the caller's containers on, and holds
# the containers it was given.

plan 26;

sub add($n, $x is rw) { $x += $n }

{
    my &g = &add.assuming(5);
    my $a = 1;
    g($a);
    is $a, 6, 'an `is rw` parameter after a primer writes the variable';
    my @a = 1, 2;
    g(@a[0]);
    is-deeply @a, [6, 2], '... an element';
    g(@a[3]);
    is @a[3], 5, '... an element that did not exist';
    my %h;
    g(%h<k>);
    is-deeply %h, {k => 5}, '... a hash entry';
    g($_) for @a[0, 1];
    is-deeply @a[0, 1], (11, 7), '... the topic';
    @a[1].&g;
    is @a[1], 12, '... called as `.&g`';
    my class O { has $.v is rw = 1 }
    my $o = O.new;
    g($o.v);
    is $o.v, 6, '... an attribute through its accessor';
    throws-like { g(3) }, X::Parameter::RW, 'a value is refused';
}

{
    sub f($x is rw, $n) { $x += $n }
    my &g = &f.assuming(*, 5);
    my $a = 1;
    g($a);
    is $a, 6, 'a place left open by `*`';
    my @a = 1;
    g(@a[0]);
    is-deeply @a, [6], '... for an element';
    sub named($x is rw, :$n) { $x += $n }
    my &h = &named.assuming(:n(4));
    h($a);
    is $a, 10, 'an assumed named argument';
}

{
    my &g = &add.assuming(5, my $b = 1);
    g();
    is $b, 6, 'an assumed variable is written';
    sub show($x, $n) { "$x$n" }
    my $a = 1;
    my &h = &show.assuming($a);
    $a = 5;
    is h(2), '52', 'an assumed variable is read when the routine runs';
    is (3, 4).map(&h).join(' '), '53 54', '... from `.map` too';
    my @a = 1, 2;
    my &i = &show.assuming(@a[0]);
    @a[0] = 7;
    is i(2), '72', 'an assumed element';
    my @g;
    for 1..3 -> $i { @g.push: &show.assuming($i) }
    is @g.map({ $_(0) }).join(' '), '10 20 30', 'each pass of a loop has its own';
    my $w = *;
    is &show.assuming($w, 3)(2), '23', 'a variable holding `*` leaves its place open';
}

{
    my class A {
        method m($n, $x is rw) { $x += $n }
        multi method mm(Int $n, $x is rw) { $x += $n }
        multi method mm(Str $n, $x is rw) { $x = $n }
    }
    my &g = A.^lookup('m').assuming(A, 5);
    my $a = 1;
    g($a);
    is $a, 6, 'a method object';
    my @a = 1;
    g(@a[0]);
    is-deeply @a, [6], '... for an element';
    my &m = A.^lookup('m');
    m(A, 5, @a[0]);
    is-deeply @a, [11], 'a method object in a `&` variable, unprimed';
    my $mm = A.^lookup('mm');
    $mm(A, 3, @a[0]);
    is-deeply @a, [14], 'the object of a multi method';
    $mm.assuming(A)('z', $a);
    is $a, 'z', '... primed';
}

{
    multi f(Int $n, $x is rw) { $x += $n }
    multi f(Str $n, $x is rw) { $x = $n }
    my &g = &f.assuming(5);
    my @a = 1;
    g(@a[0]);
    is-deeply @a, [6], 'a multi';
    my $s = 1;
    &f.assuming('q')($s);
    is $s, 'q', '... whose candidate the primer picks';
}

{
    sub f($n, $x) { "$n-$x" }
    my &g = &f.assuming(5);
    is g(1|2).raku, any('5-1', '5-2').raku, 'a Junction threads over a primed routine';
    sub t(Int $n, Int $x) { $n + $x }
    ok &t.assuming(5)(1|2) == 7, '... with typed parameters';
}
