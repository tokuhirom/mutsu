# A method, sub or block called with arguments of many types: each of the first
# four sets of types has a compiled body (ADR-22989), and further ones still
# work.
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
    has @.scale = 2, 1/2, 0.5e0;
    has $.calls = 0;
    method double($x)    { my $y = $x + $x; $y }
    method pick($a, $b)  { $a < $b ?? $a !! $b }
    method count($x)     { $!calls++; $x.Str.chars }
    method spread(@p)    { my @r = @p.kv.map(-> $i, $v { $v * @!scale[$i] + 1 }); @r }
    method narrow($k)    { my int $x = $k; $x }
}
sub triple($x) { $x * 3 }
my $m = M.new;

# One type after another, then all of them in turn.
my @args = 4, 1.5e0, 1/4, "21", True, 2 ** 70;
my @doubled = 8, 3e0, 1/2, 42, 2, 2 ** 71;
for @args -> $x { $m.double($x) for ^300 }
for ^@args -> $i { check $m.double(@args[$i]), @doubled[$i], "a method, {@args[$i].^name}" }
my $ok = True;
for ^1200 { my $i = $_ % 6; $ok = False unless $m.double(@args[$i]) eqv @doubled[$i] }
check $ok, True, 'the types in turn';

for @args -> $x { triple($x) for ^300 }
check @args.map({ triple($_) }).List, (12, 4.5e0, 3/4, 63, 3, 3 * 2 ** 70), 'a sub';

my @pairs = (1, 2), (2, 1e0), (1/2, 1), (3e0, 5/2), (1e0, 1e1), ("5", 4);
for @pairs -> ($a, $b) { $m.pick($a, $b) for ^300 }
check @pairs.map({ $m.pick(.[0], .[1]) }).List, (1, 1e0, 1/2, 5/2, 1e0, 4), 'two parameters';

$m.count($_) for flat @args xx 300;
check $m.calls, 1800, 'an effect happens once a call';

my @points = [1, 2, 3], [1e0, 2e0, 3e0], [1/2, 1/3, 1/4], [1, 1/2, 2e0], [2e0, 1, 1/2];
for ^300 { $m.spread($_) for @points }
check $m.spread(@points[0]), [3, 2.0, 2.5e0], 'a block over Ints';
check $m.spread(@points[1]), [3e0, 2e0, 2.5e0], 'over Nums';
check $m.spread(@points[2]).map(*.Num).List, (2e0, (7/6).Num, 1.125e0), 'over Rats';
check $m.spread(@points[3]), [3, 1.25, 2e0], 'over a mix';
check $m.spread(@points[4]), [5e0, 1.5, 1.25e0], 'and another';

$m.narrow(3) for ^300;
try $m.narrow(2 ** 70) for ^20;
check (try $m.narrow(2 ** 70)).defined, False, 'a native variable refuses a big Int';
check $m.narrow(5), 5, 'and takes a good one after it';

say "1..$n";
exit $failed ?? 1 !! 0;
