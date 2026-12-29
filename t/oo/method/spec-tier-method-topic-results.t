# Blocks that hand out their topic, or test it with `%%`, in a `.map` or
# `.grep` of a compiled body (ADR-22989).
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    if $got eqv $expected { say "ok $n - $what" }
    else { $failed++; say "not ok $n - $what"; note "# got {$got.raku}, expected {$expected.raku}" }
}

class M {
    has @.l;
    method above($k)  { my @r = @!l.map({ $_ > $k ?? $_ !! 0 }); @r }
    method same()     { my @r = @!l.map({ $_ }); @r }
    method total()    { @!l.map({ $_ > 1 ?? $_ !! 0 }).sum }
    method parity()   { @!l.map({ $_ %% 2 ?? 'e' !! 'o' }).join }
    method odd()      { @!l.grep({ not $_ %% 2 }).elems }
    method either()   { @!l.map({ $_ > 2 ?? $_ !! $_ < 2 ?? $_ !! 9 }).join(',') }
    method copied()   { my @r = @!l.map({ $_ > 1 ?? $_ !! 0 }); $_++ for @r; @r[0] = 7; "@r[] @!l[]" }
    method kept()     { @!l.map({ $_ }).grep({ $_ > 1 }).elems }
    method aliased()  { my @c = @!l; $_++ for @c.map({ $_ > 1 ?? $_ !! 0 }).grep({ $_ > 0 }); @c }
    method firsts()   { @!l.map({ $_ }).first({ $_ > 1 }) }
}

my $m = M.new(l => [3, 1, 4, 2]);
my $s = M.new(l => ['b', 'a']);
for ^300 {
    $m.above(1); $m.same; $m.total; $m.parity; $m.odd; $m.either; $m.copied; $m.kept; $m.aliased; $m.firsts;
    $s.same;
}
check $m.above(2), [3, 0, 4, 0], 'the topic or a constant';
check $m.same, [3, 1, 4, 2], 'the topic itself';
check $s.same, ['b', 'a'], 'strings';
check $m.total, 9, 'summed';
check $m.parity, 'ooee', '%% as a condition';
check $m.odd, 2, 'and negated in .grep';
check $m.either, '3,1,4,9', 'in both arms';
check $m.copied, '7 1 5 3 3 1 4 2', 'the array holds copies';
check $m.kept, 3, 'handed to a .grep';
check $m.aliased, [4, 1, 5, 3], 'a loop over the results writes the elements';
check $m.firsts, 3, 'one of them';
check M.new(l => [1.5, 2e0, 'x']).same, [1.5, 2e0, 'x'], 'values of many types';
check M.new(l => [[1, 2], [3]]).same, [[1, 2], [3]], 'arrays as elements';
{
    my $failure = try { M.new(l => ['x', 1]).parity; 'lived' };
    check $failure.defined, False, 'a condition that fails dies';
}

say "1..$n";
exit $failed ?? 1 !! 0;
