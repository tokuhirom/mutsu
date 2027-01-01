use Test;

# An EVAL beside a routine of its scope runs once in compiled code as well.
plan 4;

{
    my $c = 0;
    sub outer($i) {
        sub helper { $c++; 1 }
        my $s = 0;
        for ^3 { $s += EVAL 'helper()' }
        $s
    }
    my $t = 0;
    for ^100 { $t += outer($_) }
    is "$t $c", '300 300', 'EVAL of a string in a hot routine';
}

{
    my $c = 0;
    sub take-it($a, $b) { $a + $b }
    sub outer($i) {
        sub helper { $c++; 1 }
        my $n = 'helper()';
        my $s = 0;
        for ^3 { $s += take-it($n.EVAL, 1) }
        $s
    }
    my $t = 0;
    for ^100 { $t += outer($_) }
    is "$t $c", '600 300', '.EVAL as the argument of a call';
}

{
    my $c = 0;
    for ^200 {
        sub helper { $c++; 1 }
        my $n = 'helper()';
        my $x = $n.EVAL;
        my $y = EVAL($n);
        my $z = EVAL 'helper()';
    }
    is $c, 600, 'three spellings in a hot loop';
}

{
    sub gen { '4' ~ '2' }
    my $bad = 0;
    for ^200 {
        my $n := gen;
        $bad++ unless $n.EVAL == 42;
    }
    is $bad, 0, 'the routine beside it need not be called by the EVAL';
}
