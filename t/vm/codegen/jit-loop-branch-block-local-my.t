use Test;

# A hot loop whose `if` branch declares a block-local `my` (the branch body
# is a `BlockLocalScope`) runs in the JIT; the branch body keeps its
# semantics: block-local variables, shadowing, writes to outer variables,
# `next`/`last` and exceptions raised inside the branch.

plan 9;

constant N = 30_000;

{
    my int $sum = 0;
    my int $i = -1;
    while ++$i < N {
        if $i %% 3 {
            my int $base = $i * 2;
            $sum = $sum + $base;
        }
        else {
            $sum = $sum + 1;
        }
    }
    is $sum, (0, 3 ... N - 1).map(* * 2).sum + (N - N div 3), 'branch-local my in a while loop';
}

{
    my $x = 'outer';
    my @seen;
    for ^N -> $i {
        if $i == N - 1 {
            my $x = 'inner';
            @seen.push: $x;
        }
    }
    is @seen.join, 'inner', 'the branch sees its own my';
    is $x, 'outer', 'a shadowing my does not leak out of the branch';
}

{
    my int $count = 0;
    my int $i = -1;
    while ++$i < N {
        if $i %% 2 {
            my int $skip = 1;
            next if $skip;
        }
        $count = $count + 1;
    }
    is $count, N div 2, 'next inside the branch continues the loop';
}

{
    my int $i = -1;
    my int $stopped = -1;
    while ++$i < N {
        if $i == 20_000 {
            my int $at = $i;
            $stopped = $at;
            last;
        }
    }
    is $stopped, 20_000, 'last inside the branch leaves the loop';
    is $i, 20_000, 'and no iteration ran after it';
}

{
    my int $i = -1;
    my $caught;
    try {
        while ++$i < N {
            if $i == 25_000 {
                my $msg = "boom at $i";
                die $msg;
            }
        }
        CATCH { default { $caught = .message } }
    }
    is $caught, 'boom at 25000', 'an exception inside the branch propagates';
}

{
    my @out;
    my int $i = -1;
    while ++$i < N {
        if $i >= N - 3 {
            my $v = $i;
            @out.push: $v;
        }
    }
    is @out.join(','), (N - 3 .. N - 1).join(','), 'each iteration gets a fresh branch my';
}

{
    my int $n = 0;
    for ^N -> $i {
        if $i %% 1000 {
            my $s = 0;
            $s++;
            $n = $n + $s;
        }
    }
    is $n, N div 1000, 'a branch my starts fresh on every entry';
}
