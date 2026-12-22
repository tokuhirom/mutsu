use Test;

plan 13;

# A FIRST phaser used as a term yields its value on every iteration, but
# runs its body only on the first one (#22971).
{
    my $i = 0;
    my @got = (^3).map: { (FIRST ++$i) };
    is-deeply @got, [1, 1, 1], 'FIRST term in a map block yields its value each time';
    is $i, 1, 'its body ran once';
}

{
    my $i = 0;
    my @got;
    for ^3 { @got.push: (FIRST ++$i) }
    is-deeply @got, [1, 1, 1], 'FIRST term in a for body';
    is $i, 1, 'body ran once in the for loop';
}

{
    my $i = 0;
    my @got;
    for ^2 { if 1 { @got.push: (FIRST ++$i) } }
    is-deeply @got, [1, 2], 'FIRST term in an if block runs again per entry of the block';
}

{
    my $i = 0;
    sub f { (FIRST ++$i) }
    my @got = f() xx 3;
    is-deeply @got, [1, 1, 1], 'FIRST term in a routine keeps its value across calls';
}

{
    my $i = 0;
    sub g { (state $x = ++$i) }
    g() for ^3;
    is $i, 1, 'parenthesized state initializer runs once per closure';
}

# A FIRST written as a block's last statement gives the block its value on
# every pass, and still runs first (#23004).
{
    my $i = 0;
    is-deeply (^3).map({ FIRST ++$i }).List, (1, 1, 1), 'trailing FIRST in a map block';
    is-deeply (do for ^3 { FIRST ++$i }).List, (2, 2, 2), 'trailing FIRST in a for body';
    sub f { FIRST ++$i }
    is-deeply (f(), f()), (3, 3), 'trailing FIRST in a routine';
    is (do { FIRST ++$i }), 4, 'trailing FIRST in a do block';
    my @order;
    (^2).map({ @order.push: 'a'; FIRST @order.push: 'f' }).eager;
    is-deeply @order, ['f', 'a', 'a'], 'it still runs before the rest of the body';
    is-deeply (^2).map({ FIRST say "first" }).List, (True, True), 'a statement body gives its value';
}
