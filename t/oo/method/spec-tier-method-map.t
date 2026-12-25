# `my @x = @a.map(-> $v {...})` and `my @x = @a.kv.map(-> $k, $v {...})` in a
# compiled body (ADR-22989): the block runs per element with no closure, no
# `.kv` Seq and no `.map` Seq made, and nothing may tell.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

use lib $?FILE.IO.parent(4).child('t/fixtures/spec-tier-method-map/lib');
use SpecTierSpans;

class M {
    method scale(@p, $k)   { my @r = @p.map(-> $x { $x * $k + 1 }); @r }
    method both(@p, $k)    { my @r = @p.kv.map(-> $i, $x { $i + $x * $k }); @r }
    method table(@p, %c)   { my @r = @p.kv.map(-> $i, $x { %c<min>[$i] + $x * %c<length>[$i] }); @r }
    method affine(@point is copy, $j, %b) {
        if $j ~~ Str {
            my %calc = SpecTierSpans::spans([0e0, 0e0], [1e0, 1e0], :!mid, by => 1);
            my @res = @point;
            @res[0] = %calc<min>[1];
            return %(point => @res, jacobian => $j)
        }
        else {
            my %calc = SpecTierSpans::spans(%b<a>, %b<b>, :!mid, by => 2);
            my @res = @point.kv.map(-> $i, $p { %calc<min>[$i] + ($p * %calc<length>[$i]) });
            my $rj = $j * %calc<jacobian>;
            return %(point => @res, jacobian => $rj)
        }
    }
    method writes(@p, $k)  { my @r = @p.map(-> $x { $x * $k }); @r[0] = 9e0; @r.push: 7e0; [@p.elems, @r] }
    method closes(@p, $k)  { my @r = @p.map(-> $x { $x * $k }); my &f = { @r.push(1e0); @r.elems }; f(); f(); @r }
    method later(@p, $k) {
        my @r = @p.map(-> $x { $x + $k });
        my @s = <a b>.map({ @r[0] ~ $_ });
        @r[1] = 0e0;
        (@r, @s)
    }
    method divides(@p, $k) { my @r = @p.map(-> $x { $x div $k }); @r }
}

my $m = M.new;
my @p = 1e0, 2e0;
my %b = a => [1e0, 2e0], b => [3e0, 4e0];
my %c = min => [1e0, 2e0], length => [3e0, 4e0];

# Enough calls for the body to be compiled, then the last answer.
sub hot(&call) {
    my $r;
    $r = call() for ^1200;
    $r
}

check hot({ $m.scale(@p, 3e0) }), [4e0, 7e0], '.map with a captured parameter';
check $m.scale([1, 2, 3], 2), [3, 5, 7], 'then a list of another kind';
check $m.scale([1e0, 'x' eq 'x' ?? 2 !! 0], 2), [3e0, 5], 'and a mixed one';
check $m.scale([], 3e0), [], 'and an empty one';
check hot({ $m.both(@p, 3e0) }), [3e0, 7e0], '.kv.map';
check hot({ $m.table(@p, %c) }), [4e0, 10e0], 'subscripts of a captured hash';
check $m.table([1e0], { min => [5e0], length => [1e0] }), [6e0], 'of another hash';
check hot({ $m.affine(@p, 2e0, %b) }), %(point => [7e0, 18e0], jacobian => 4e0), 'the declared hash is captured';
check $m.affine(@p, 'odd', %b), %(point => [0e0, 2e0], jacobian => 'odd'), 'the other branch declares the same names';
check @p, [1e0, 2e0], 'the argument kept its elements';
check hot({ $m.writes(@p, 2e0) }), [2, [9e0, 4e0, 7e0]], 'the result is an Array of its own';
check hot({ $m.closes(@p, 2e0) }), [2e0, 4e0, 1e0, 1e0], 'a later closure shares the array';
check hot({ $m.later(@p, 1e0) }), ([2e0, 0e0], ['2a', '2b']), 'a later block reads it';
check hot({ $m.divides([6, 9], 3) }), [2, 3], 'an operator that can fail';

my $died = '';
{
    my $r = $m.divides([6, 9], 0);
    my $s = ~$r[0];
    CATCH { default { $died = 'died' } }
}
check $died, 'died', 'and does';
check $m.divides([6, 9], 3), [2, 3], 'the body still works after that';

# A hole or an undefined element reaches the block as the frame passes it.
{
    my @h; @h[1] = 2e0;
    my $r = try { quietly $m.scale(@h, 1e0) };
    check $r.elems, 2, 'a hole';
}

# Overriding `map` in a subclass of Array.
{
    class Loud is Array { method map(&b) { ('loud',) } }
    my $l = Loud.new(1e0, 2e0);
    check hot({ $m.scale($l, 3e0) }), ['loud'], q{a subclass's own `map`};
}

say "1..$n";
exit $failed ?? 1 !! 0;
