use Test;

plan 12;

# `my $y := $i` aliases a native `int` variable's container (#22399): the
# alias and the source share one cell, which keeps the `int` type.
{
    my int $i = 1;
    my $y := $i;
    $i = 5;
    is $y, 5, 'a store to the native source shows through the alias';
    $y = 7;
    is $i, 7, 'a store through the alias reaches the native source';
    dies-ok { $y = "a" }, 'the alias keeps the native type';
    is $i, 7, 'a refused store leaves the source alone';
}

# In a loop: each iteration binds a fresh alias, and the counter keeps
# stepping through the shared cell.
{
    sub f(int $n) {
        my int $j = 0;
        my $r;
        my @seen;
        while $j < $n {
            my $z := $j;
            @seen.push($z);
            $r = $z;
            $j = $j + 1;
        }
        ($r, @seen.join(','))
    }
    my ($last, $all) = f(5);
    is $last, 4, 'the last alias read the last counter value';
    is $all, '0,1,2,3,4', 'every iteration read the current counter';
}

# A store through an alias made in the loop body steps the counter too.
{
    sub g(int $n) {
        my int $j = 0;
        my $count = 0;
        while $j < $n {
            my $z := $j;
            $z = $z + 2;
            $count++;
        }
        ($j, $count)
    }
    my ($j, $count) = g(10);
    is $j, 10, 'stores through the alias reach the counter';
    is $count, 5, 'the loop ran once per two steps';
}

# The counter steps past the alias in place, also with `++`.
{
    my int $k = 0;
    my $w := $k;
    $k++ for ^3;
    is $w, 3, '++ on the native source shows through the alias';
    $k = $k - 1;
    is $w, 2, 'a decrement shows through the alias';
}

# The same with a `num` source.
{
    my num $n = 1e0;
    my $m := $n;
    $n = 2.5e0;
    is $m, 2.5e0, 'a native num source shares its container';
    dies-ok { $m = "x" }, 'the num alias keeps the native type';
}
