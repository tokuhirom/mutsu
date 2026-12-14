use Test;

# A native-typed scalar declared in a loop body or routine starts from its
# native zero on every pass, whether it is declared bare or initialized, and
# an initialized one holds its own initializer (#18034: the declaration's
# baked-slot lane seeds the slot directly).

plan 12;

{
    my @seen;
    for ^3 {
        my int $x;
        my num $n;
        my str $s;
        @seen.push: "$x|$n|$s";
        $x = 5; $n = 1.5e0; $s = "set";
    }
    is-deeply @seen, ["0|0|", "0|0|", "0|0|"], 'bare native declarations start at zero each iteration';
}

{
    my @m;
    loop (my int $i = 0; $i < 4; $i++) {
        my int $m = $i < 3 && !($i == 1);
        @m.push: $m;
    }
    is-deeply @m, [1, 0, 1, 0], 'an initialized my int in a C-style loop holds its Bool initializer as 1/0';
}

{
    my int $s = 0;
    loop (my int $p = 1; $p <= 1000; $p++) {
        my int $m = $p %% 7;
        $s = $s + $m;
    }
    is $s, 142, 'a per-iteration my int feeds an accumulator';
}

sub g(int $k) {
    my int $q = $k * 2;
    my uint8 $u = 300;
    my int32 $w;
    "$q $u $w"
}
is g(3), '6 44 0', 'routine-scoped native declarations: init, wraparound, zero';
is g(4), '8 44 0', 'a second call starts fresh';

{
    my int $outer = 7;
    {
        my int $inner;
        $inner += $outer;
        is $inner, 7, 'an inner native declaration starts at zero';
    }
    is $outer, 7, 'the outer variable is untouched';
}

{
    my @r;
    for ^2 {
        my int $c;
        my $f = -> { $c++ };
        $f(); $f();
        @r.push: $c;
    }
    is-deeply @r, [2, 2], 'a closure over a per-iteration my int sees a fresh slot each pass';
}

{
    my int $x;
    throws-like { $x = "abc" }, Exception, 'a native int still refuses a Str';
    $x = 3;
    is $x, 3, 'and accepts an Int';
}

{
    my num $n;
    $n = 2e0;
    is $n, 2e0, 'my num stores a Num';
    my str $t;
    $t ~= "ab";
    is $t, 'ab', 'my str starts empty and appends';
}
