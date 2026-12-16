# A sigilless `my \y = EXPR` in a `while` body keeps the loop on the native
# loop kernel: its constant mark and its lean term mark do nothing there.
# Every answer is the same as on the interpreter.
use Test;

plan 6;

sub sum-next(int $n) {
    my int $i = 0;
    my $x = 0;
    while $i < $n { my \y = $i + 1; $x = $x + y; $i = $i + 1 }
    $x
}
is sum-next(10), 55, 'a sigilless value read in the same iteration';
is sum-next(1000), 500500, 'enough iterations to compile the loop';

sub last-double(int $n) {
    my int $i = 0;
    my $x = 0;
    while $i < $n { my \y = $i * 2; $x = y; $i = $i + 1 }
    $x
}
is last-double(500), 998, 'the last iteration\'s value survives the loop';

sub concat(int $n) {
    my int $i = 0;
    my $s = '';
    while $i < $n { my \y = "a$i"; $s = $s ~ y; $i = $i + 1 }
    $s
}
is concat(3), 'a0a1a2', 'a sigilless Str';

sub immutable(int $n) {
    my int $i = 0;
    my $x = 0;
    my $failed = 0;
    while $i < $n {
        my \y = $i + 1;
        try { y = 5; CATCH { default { $failed++ } } }
        $x = $x + y;
        $i = $i + 1;
    }
    "$x $failed"
}
is immutable(4), '10 4', 'a sigilless term stays immutable';

sub nested(int $n) {
    my int $i = 0;
    my int $t = 0;
    while $i < $n {
        my int $j = 0;
        while $j < 3 { my \y = $i * $j; $t = $t + y; $j = $j + 1 }
        $i = $i + 1;
    }
    $t
}
is nested(100), 14850, 'a sigilless term in a nested loop';
