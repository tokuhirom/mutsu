# `my $x` of the same name in two branches of a method, and a `with` whose
# condition is false, in methods called often enough to be compiled (ADR-22739).
use Test;

plan 17;

class C {
    has $.t is rw;
    has @.seen;
    method both($n) {
        if $n %% 2 {
            my $k = $n * 2;
            my @a = $n, $k;
            return @a.join('-');
        } else {
            my $k = $n * 3;
            return $k + 1;
        }
    }
    method unset($n) {
        if $n > 10 { my $k = $n; return $k }
        my $r = 'none';
        if $n < 5 { my $k; $r = $k.defined }
        $r
    }
    method late($n) {
        my $sum = 0;
        for ^3 -> $i {
            if $i == 1 { my $v = $n; $sum += $v } else { my $v = $i; $sum += $v }
        }
        $sum
    }
    method with-attr($x) {
        my $j = 1;
        with $!t { $j = $!t * 2 }
        $x * $j
    }
    method with-else($x) {
        my $j = 1;
        with $!t { $j = $_ } else { $j = -1 }
        $x * $j
    }
    method keeps($n) {
        if $n %% 2 { my $v = $n; @!seen.push: { $v } }
        else { my $v = -$n; @!seen.push: { $v } }
        1
    }
    method typed($n) {
        if $n %% 2 { my Int $v = $n; return $v }
        else { my Str $v = "s$n"; return $v }
    }
}

my $c = C.new;
my @r;
@r = (^400).map({ $c.both($_) });
is @r[4], '4-8', 'the first branch';
is @r[5], 16, 'the second branch';
is @r[398], '398-796', 'the first branch, later';
is @r[399], 1198, 'the second branch, later';

$c.unset($_) for ^400;
is $c.unset(20), 20, 'a value in the first branch';
is $c.unset(3), False, 'a declaration without a value is undefined';
is $c.unset(7), 'none', 'neither branch';

my $last;
$last = $c.late($_) for ^400;
is $last, 401, 'branches inside a loop';

$last = $c.with-attr($_) for ^400;
is $last, 399, 'an undefined attribute skips the block';
$last = $c.with-else($_) for ^400;
is $last, -399, '... and runs the else';
$c.t = 5;
is $c.with-attr(3), 30, 'the attribute is defined now';
is $c.with-else(3), 15, '... and is the topic';
$last = $c.with-attr($_) for ^400;
is $last, 3990, 'defined, many times';

$c.keeps($_) for ^300;
is $c.seen[10]().Int, 10, 'a closure keeps the first variable';
is $c.seen[299]().Int, -299, '... and the second';

$c.typed($_) for ^400;
is $c.typed(8), 8, 'two types under one name';
is $c.typed(9), 's9', '... each in its branch';
