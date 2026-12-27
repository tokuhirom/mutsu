# `&!f(...)` with attributes and method calls among its arguments, called often
# enough for the method to be compiled (ADR-22739). The callee decides per
# argument whether it takes the value or the caller's container.
use Test;

plan 15;

class Gen {
    has &.f is rw;
    has $.n is rw = 5;
    has $.d = 2;
    method attr($x)    { &!f($x, $!n) }
    method accessor()  { &!f(self.d, self.n) }
    method points($x)  { (^self.d).map({ &!f($x, $_, self.d, $!n) }).List }
    method nested($x)  { &!f(&!f($x, $!n), $!n) }
    method in-block($x) { my @p = (^2).map({ &!f($_, $!n) }); @p.join(',') }
}

my $g = Gen.new(f => -> $a, $b { $a * 10 + $b });
my $last;
$last = $g.attr($_) for ^600;
is $last, 5995, 'an attribute as an argument';
$last = $g.accessor for ^600;
is $last, 25, 'method calls as arguments';
$last = $g.nested(1) for ^600;
is $last, 155, 'the same attribute called in an argument';
$last = $g.in-block(1) for ^600;
is $last, '5,15', 'called in the block of a map';

# The callee changes: the method asks the new one.
$g.f = -> $a, $b is rw { $b = $b + 1; $a };
is $g.attr(7), 7, 'a callee with an `is rw` parameter answers';
is $g.n, 6, '... and writes the attribute';
$g.attr(7) for ^300;
is $g.n, 306, '... each time';
is $g.accessor, 2, 'an accessor passed to it';
is $g.n, 307, '... is written too';

$g.f = -> $a, \b { b = 1; $a };
$g.attr(3);
is $g.n, 1, 'a raw parameter writes the attribute';

$g.f = -> $a, $b is copy { $b = 99; $a + $b };
is $g.attr(1), 100, 'a copy';
is $g.n, 1, '... leaves the attribute alone';

$g.f = -> $a, $b { $b.WHAT.^name };
$g.n = 'str';
is $g.attr(1), 'Str', 'the attribute has another type now';

my $p = Gen.new(f => -> $n, $i, $d, $m { $n * 0.5e0 + $i + $d * $m });
my $list;
$list = $p.points(3) for ^600;
is $list.join(' '), '11.5 12.5', 'four arguments in the block of a map';

my @kept;
my $k = Gen.new(f => -> *@a { @kept.push: @a.List; +@a });
$k.attr($_) for ^300;
is @kept.tail.join(','), '299,5', 'a slurpy callee';
