use Test;

# #22468: a method whose body ends in `C.new(k => e, ...)` (the "method
# returns a new value object" shape) runs as a method kernel that builds the
# object as the construction site's direct lane does. Every answer must be
# the ordinary call's: the right class and attributes on every call, a
# construction that runs user code (TWEAK, a typed attribute) still
# running it, and a subclass receiver still building the class
# the body names.

plan 14;

class Point {
    has $.x;
    has $.y;
    method len2()    { $.x * $.x + $.y * $.y }
    method shift($d) { Point.new(x => $.x + $d, y => $.y - $d) }
    method moved($d) { Point.new(:x($!x + $d), :y($!y)) }
    method named()   { Point.new(x => $.x ~ 'a', y => 'b') }
}

{
    my $acc = 0;
    for 1 .. 2000 -> $i {
        my $p = Point.new(x => $i % 100, y => $i % 37);
        $acc += $p.shift(1).len2;
    }
    my $want = 0;
    for 1 .. 2000 -> $i {
        my ($x, $y) = $i % 100 + 1, $i % 37 - 1;
        $want += $x * $x + $y * $y;
    }
    is $acc, $want, 'a hot loop over a constructing method';
}

{
    my $p = Point.new(x => 3, y => 4);
    my $q;
    $q = $p.shift(2) for ^500;
    isa-ok $q, Point, 'the constructed object has the named class';
    is $q.x, 5, 'first attribute';
    is $q.y, 2, 'second attribute';
    nok $q === $p.shift(2), 'every call builds a fresh object';
}

{
    my $p = Point.new(x => 3, y => 4);
    my $q;
    $q = $p.moved(1) for ^500;
    is "{$q.x} {$q.y}", '4 4', 'colon-pair arguments and attribute reads';
    my $s;
    $s = $p.named for ^500;
    is "{$s.x} {$s.y}", '3a b', 'string arguments';
}

{
    class Sub3D is Point { has $.z = 9 }
    my $r;
    $r = Sub3D.new(x => 1, y => 1).shift(1) for ^500;
    is $r.WHAT.^name, 'Point', 'a subclass receiver still builds the named class';
}

{
    my $tweaks = 0;
    class Tw {
        has $.v;
        submethod TWEAK() { $tweaks++ }
        method next() { Tw.new(v => $!v + 1) }
    }
    my $t = Tw.new(v => 0);
    $t = $t.next for ^300;
    is $t.v, 300, 'a class with TWEAK';
    is $tweaks, 301, 'TWEAK ran for every construction';
}

{
    class Typed {
        has Int $.v;
        method bad() { Typed.new(v => 'no') }
        method good($n) { Typed.new(v => $n) }
    }
    my $g = Typed.new(v => 1);
    $g = $g.good($_) for ^300;
    is $g.v, 299, 'a typed attribute';
    dies-ok { Typed.new(v => 1).bad }, 'a type mismatch still dies';
}

{
    my class Inner { has $.v }
    class Outer {
        has $.v;
        method wrap() { Inner.new(v => $!v) }
    }
    my $o = Outer.new(v => 7);
    my $in;
    $in = $o.wrap for ^300;
    is $in.WHAT.^name, 'Inner', 'a lexical class named in the body';
    is $in.v, 7, 'its attribute';
}
