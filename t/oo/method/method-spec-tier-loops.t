use Test;

# `for ^$n -> $i { ... }` in compiled bodies of the specializing tier
# (ADR-22739 S3). Each method runs past the settle point (called in sink
# position, as the tier is entered there); the results must be those of its
# frame, also when a frame continues the body in the middle of an iteration
# (MUTSU_SPEC_STRESS=1 stops every run at its first op after an effect).

plan 8;

my constant N = 1500;

class Acc {
    has $.sum = 0;
    has $.last = 0;
    has &.f;
    has @.seen;
    method run($n) {
        my $s = 0;
        for ^$n -> $i {
            $s = $s + $i;
            $!last = $i;
        }
        $!sum = $!sum + $s;
    }
    method calls(Int $n) {
        my $s = 0;
        for ^$n -> $i {
            $s = $s + &!f($i);
        }
        $!sum = $!sum + $s;
    }
    method twice(Int $n) {
        my $s = 0;
        for ^$n -> $i { $s = $s + $i }
        for ^$n -> $j { $s = $s + $j * 10 }
        $!sum = $!sum + $s;
    }
}

my $a = Acc.new;
$a.run(10) for ^N;
is $a.sum, N * 45, 'a loop accumulates into a my';
is $a.last, 9, 'a loop stores an attribute';

my $b = Acc.new(f => -> $x { $x * 2 });
$b.calls(10) for ^N;
is $b.sum, N * 90, 'a loop calls a code attribute';

my $c = Acc.new(f => -> $x { next if $x == 3; $x });
$c.calls(6) for ^N;
is $c.sum, N * 12, 'a next raised in a call goes to the loop';

my $d = Acc.new(f => -> $x { last if $x == 3; $x });
$d.calls(6) for ^N;
is $d.sum, N * 3, 'a last raised in a call ends the loop';

my $e = Acc.new;
$e.run(0) for ^N;
is $e.sum, 0, 'an empty range runs no iteration';

my $f = Acc.new;
$f.twice(4) for ^N;
is $f.sum, N * 66, 'two loops in one body';

# The range's end changes kind: a Num end is left to the frame.
my $g = Acc.new;
$g.run(3) for ^N;
$g.run(2.5e0);
is $g.sum, N * 3 + 3, 'a Num end';
