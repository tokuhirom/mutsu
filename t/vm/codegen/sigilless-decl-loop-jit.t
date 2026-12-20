use Test;

# A loop body holding a sigilless or `constant` declaration (#22399): the
# loop runs through the JIT and the declarations keep their meaning.

plan 5;

sub sum(int $n) {
    my int $i = 0;
    my $s = 0;
    while $i < $n {
        my \y = $i;
        $s = $s + y;
        $i = $i + 1;
    }
    $s
}
is sum(200), 19900, 'a sigilless declaration reads the value each iteration';

sub alias(int $n) {
    my @a = 0 xx 4;
    my int $i = 0;
    while $i < $n {
        my $v = @a[$i % 4];
        my \y = $v;
        y = y + 1;
        @a[$i % 4] = $v;
        $i = $i + 1;
    }
    @a
}
is alias(100).join(','), '25,25,25,25', 'a sigilless declaration aliases its source container';

sub readonly(int $n) {
    my int $i = 0;
    my $r = 0;
    while $i < $n {
        my \y = $i + 1;
        $r++ unless try { y = 0; True };
        $i = $i + 1;
    }
    $r
}
is readonly(50), 50, 'a sigilless declaration of a value stays readonly';

sub const(int $n) {
    my int $i = 0;
    my $s = 0;
    while $i < $n {
        constant K = 3;
        $s = $s + K;
        $i = $i + 1;
    }
    $s
}
is const(100), 300, 'a constant inside the loop body';

sub fresh(int $n) {
    my int $i = 0;
    my @seen;
    while $i < $n {
        my \y = $i * 2;
        @seen.push: y;
        $i = $i + 1;
    }
    @seen
}
is fresh(5).join(','), '0,2,4,6,8', 'each iteration declares a fresh term';
