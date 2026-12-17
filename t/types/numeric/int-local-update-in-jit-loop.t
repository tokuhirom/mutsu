use Test;

# `$i = $i + k` / `$i = $i - k` on a `my int` local, in a `while` loop whose
# body holds a call (so the loop runs in the JIT body, not the loop kernel),
# runs as one fused step. Every shape keeps its answer, including the ones
# that fall back to the generic ops.

plan 8;

class C { has $.v; method m() { 1 } }
my $o = C.new(v => 1);

{
    my $t = 0;
    my int $i = 0;
    while $i < 5000 {
        $t = $t + $o.m();
        $i = $i + 1;
    }
    is $i, 5000, '$i = $i + 1 steps the counter';
    is $t, 5000, '... and the call runs once per step';
}

{
    my int $i = 9000;
    my int $n = 0;
    while $i > 0 {
        $o.m();
        $i = $i - 3;
        $n++;
    }
    is $i, 0, '$i = $i - 3 counts down';
    is $n, 3000, '... in the right number of steps';
}

{
    my int $i = 9223372036854775807 - 2000 * 5;
    my int $n = 0;
    while $n < 2001 {
        $o.m();
        $i = $i + 5;
        $n = $n + 1;
    }
    is $i, -9223372036854775804, 'an update past the top of int wraps';
}

{
    my int $i = 0;
    my &peek = { $i };
    my $seen = 0;
    while $i < 3000 {
        $seen = peek();
        $i = $i + 2;
    }
    is $seen, 2998, 'a closure reading the variable sees every update';
}

{
    my int $i = 0;
    my $last = 0;
    while $i < 3000 {
        $last = $o.m() + $i;
        $i = $i + -1 + 2;
    }
    is $last, 3000, 'a negative constant inside the expression';
}

{
    my int $i = 0;
    my $ok = True;
    while $i < 3000 {
        $o.m();
        $i = $i + 1;
        $ok = False if $i > 3000;
    }
    ok $ok && $i == 3000, 'the loop condition reads the updated slot';
}
