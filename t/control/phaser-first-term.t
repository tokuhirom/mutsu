use Test;

plan 7;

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
