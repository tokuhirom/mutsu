# `do { ... }` in value position in a compiled method body (ADR-22739).
#
# Every method runs often enough to be compiled. `use Test` would keep light
# sub calls off the tier, so the assertions print their own TAP.

my $n = 0;
sub check($got, $expected, $name) {
    $n++;
    if $got eqv $expected { say "ok $n - $name" }
    else {
        say "not ok $n - $name";
        say "# got {$got.raku}, expected {$expected.raku}";
    }
}

my $t = 7;
my @log;

class Counter {
    has $.n is rw = 0;
    has $.lines is rw;
    method bump { $!n++; $!n }
    method boom($x) { die "boom $x" if $x < 0; $x }
    method mark($x) { @log.push($x); $x }
}

class A {
    has $.k = 2;
    has $.c = Counter.new;

    method scalar($a) { my $x = do { my $t = $a + 1; $t * $!k }; $x + 1 }
    method shadow($a) { my $x = do { my $t = $a + 1; $t * 2 }; $x + $t }
    method sibling($a) {
        my $x = do { my $u = $a + 1; $u * 2 };
        my $y = do { my $v = $x + 1; $v * 3 };
        $x + $y
    }
    method same-name($a) {
        my $x = do { my $u = $a + 1; $u * 2 };
        my $y = do { my $u = $x + 1; $u * 3 };
        $x + $y
    }
    method branch($a) {
        return do if $a %% 2 { my $h = $a div 2; $h + $!k } else { my $o = $a * 3; $o - 1 }
    }
    method outer-write($a) { my $sum = 1; my $x = do { my $u = $a * 2; $sum = $sum + $u; $u }; $sum * 100 + $x }
    method effects($a) {
        my $x = do { my $u = $.c.bump; my $w = $.c.mark($a); $u + $w };
        $x
    }
    method operands($a) { 1000 + do { my $u = $a; $.c.mark($u) + 1 } * 2 }
    method dies($a) { my $x = do { my $u = $a; $.c.boom($u) + 1 }; $x }
    method in-try($a) { my $x = try { $.c.boom($a) }; my $y = do { my $u = $x // -1; $u * 2 }; $y }
    method uninit($a) { my $x = do { my $u; $u = $a if $a > 3; $u // 'none' }; $x }
    method blk($a, &f) { my $x = do { my $u = $a; f($u) }; $x }
    method list($a) { my $x = do { my $u = $a; ($u, $u + 1) }; $x.elems + $x[1] }
    method failing($a) { my $x = do { my $u = $a; $u < 0 ?? Failure.new("soft") !! $u }; $x.defined }
    method empty($a) { my $x = do { }; $x.defined ?? 'def' !! 'undef' }
}

my $o = A.new;
my ($s1, $s2, $s3, $s4, $s5, $s6, $s7, $s8) = 0 xx 8;
for ^400 -> $i {
    $s1 += $o.scalar($i);
    $s2 += $o.shadow($i);
    $s3 += $o.sibling($i);
    $s4 += $o.same-name($i);
    $s5 += $o.branch($i);
    $s6 += $o.outer-write($i);
    $s7 += $o.list($i);
}
check $s1, 160800, 'the block has a my of its own';
check $s2, 163200, 'an outer variable of the same name is back after the block';
check $s3, 642800, 'two blocks';
check $s4, 642800, 'two blocks that declare the same name';
check $s5, (^400).map({ $_ %% 2 ?? $_ div 2 + 2 !! $_ * 3 - 1 }).sum, 'return do if';
check $s6, (^400).map({ (1 + $_ * 2) * 100 + $_ * 2 }).sum, 'a store to a my of the body';
check $s7, (^400).map({ $_ + 3 }).sum, 'a list as the value';

my $e = 0;
$e += $o.effects($_) for ^300;
check $e, (^300).map({ $_ + $_ + 1 }).sum, 'calls in the block run once each';
check $o.c.n, 300, 'and leave their effects once';
check @log.elems, 300, 'in order';
@log = ();
my $p = 0;
$p += $o.operands($_) for ^300;
check $p, (^300).map({ 1000 + ($_ + 1) * 2 }).sum, 'values below the block on the stack';
check @log[299], 299, 'the call ran';

my $d = 0;
$d += $o.dies($_) for ^300;
check $d, (^300).map(* + 1).sum, 'a block whose call may die';
try $o.dies(-3);
check $!.message, 'boom -3', 'the error leaves the block and the method';
my @names = $!.backtrace.list.grep(!*.is-setting).map(*.subname).head(3);
check @names.join(','), 'boom,,dies', 'the backtrace shows a frame for the block';
$d = 0;
$d += $o.dies($_) for ^10;
check $d, 55, 'and the next calls are unharmed';

my $w = 0;
$w += $o.in-try($_ - 100) for ^300;
check $w, (^300).map({ $_ < 100 ?? -2 !! ($_ - 100) * 2 }).sum, 'after a try';
check (^300).map({ $o.uninit($_ % 6) }).tail(6).join(','), 'none,none,none,none,4,5', 'a my without a value is fresh each time';
my $f = 0;
$f += $o.blk($_, -> $x { $x + 1 }) for ^300;
check $f, (^300).map(* + 1).sum, 'a call of a code parameter';
check (^300).map({ $o.failing($_ - 150) }).grep(* === True).elems, 150, 'a Failure is the value';
check (^300).map({ $o.empty($_) }).unique.join(','), 'undef', 'an empty block';
say "1..$n";
