# Methods whose value is a parameter itself, and small arithmetic methods that
# get other numbers than the ones a kernel takes (ADR-22739).
use Test;

plan 41;

class M {
    has $.n is rw = 0;
    method same($p) { $p }
    method pick($a, $b, $f) { $f ?? $a !! $b }
    method early($a, $f) { return $a if $f; 0 }
    method typed(Int $p) { $p }
    method ret($p --> Int) { $p }
    method count($p) { $!n++; $p }
    method calc($p, $q) { $p * $q + $q }
    method twice($p) { self.same($p) + self.same($p) }
    method named(:$p) { $p }
    method copy($p is copy) { $p }
    method rwp($p is rw) { $p }
    method raw(\p) { p }
}
my $m = M.new;
my $x;

for (1, 2.5, 3e0, "s", True, 1+2i, Int, Any) -> $v {
    $x = $m.same($v) for ^300;
    is-deeply $x, $v, "same: {$v.raku}";
}
my @a = 1, 2;
$x = $m.same(@a) for ^300;
is-deeply $x, [1, 2], 'same: an Array';
$x[0] = 5;
is @a[0], 5, '... the very Array';
my $n = 0;
$n++ for $m.same((1, 2));
is $n, 1, 'a List comes back as one item';
$n = 0;
$n++ for $m.same(@a);
is $n, 1, '... and an Array';
my $o = M.new;
$x = $m.same($o) for ^300;
ok $x === $o, 'an object';
my %h = a => 1;
$x = $m.same(%h) for ^300;
is-deeply $x, { a => 1 }, 'a Hash';

dies-ok { $m.same(1) = 2 }, 'the result is not assignable';
dies-ok { $m.same(1.5) = 2 }, '... for a Rat';
my $v = 1.5;
$x = $m.same($v) for ^300;
$x = 9;
is $v, 1.5, 'the caller variable stays';
my $b := $m.same($v);
$v = 7;
is $b, 1.5, 'a bound result does not follow the variable';

$x = $m.pick(1, 2.5, $_ %% 2) for ^300;
is-deeply $x, 2.5, 'pick: the last branch';
is-deeply $m.pick(1, 2.5, True), 1, '... the other one';
$x = $m.early(1.5, True) for ^300;
is-deeply $x, 1.5, 'an explicit return';
is-deeply $m.early(1.5, False), 0, '... not taken';
$x = $m.typed(3) for ^300;
is-deeply $x, 3, 'a typed parameter';
throws-like { $m.typed("a") }, X::TypeCheck::Binding::Parameter, '... still checked';
$x = $m.ret(3) for ^300;
is-deeply $x, 3, 'a return type';
throws-like { $m.ret("a") }, X::TypeCheck::Return, '... still checked';
$x = $m.count(1.5) for ^300;
is-deeply $x, 1.5, 'after a store';
is $m.n, 300, '... which ran once a call';
$x = $m.twice(1.5) for ^300;
is-deeply $x, 3.0, 'as an operand';
$x = $m.named(p => 1.5) for ^300;
is-deeply $x, 1.5, 'a named parameter';
$x = $m.copy(1.5) for ^300;
is-deeply $x, 1.5, 'a copied parameter';
$x = $m.rwp($v) for ^300;
is $x, 7, 'an rw parameter';
$x = $m.raw($v) for ^300;
is $x, 7, '... and a raw one';

my @m = (1, 2.5, 3).map(-> $p { $p });
@m = (1, 2.5, 3).map(-> $p { $p }) for ^300;
@m[1] = 4;
is-deeply @m, [1, 4, 3], 'a map block that returns its parameter';

$x = $m.calc(2, 3) for ^300;
is-deeply $x, 9, 'calc: Ints';
$x = $m.calc(0.5, 3) for ^300;
is-deeply $x, 4.5, '... then a Rat';
$x = $m.calc(0.5, 2e0) for ^300;
is-deeply $x, 3e0, '... a Rat and a Num';
$x = $m.calc(1+1i, 2) for ^300;
is-deeply $x, 4+2i, '... Complex';
$x = $m.calc(2, 3) for ^300;
is-deeply $x, 9, '... Ints again';
is-deeply $m.calc("2", "3"), 9, '... Strs';
is-deeply $m.calc(2**62, 4), 2**64 + 4, '... a big result';
