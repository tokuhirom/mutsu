use Test;

# An atomic operator in the body of a `hyper for` / `race for` counts in the
# one variable all batches share (#23525).
plan 6;

{
    my atomicint $n = 0;
    race for 1..5 { $n⚛++ }
    is $n, 5, 'race for: a post-increment';
}
{
    my atomicint $n = 0;
    hyper for 1..5 { $n⚛++ }
    is $n, 5, 'hyper for: a post-increment';
}
{
    my atomicint $n = 0;
    race for 1..10000 { $n⚛++ }
    is $n, 10000, 'over many batches';
}
{
    my atomicint $n = 0;
    race for 1..1000 { ++⚛$n }
    is $n, 1000, 'a pre-increment';
}
{
    my atomicint $n = 1000;
    hyper for 1..1000 { $n⚛-- }
    is $n, 0, 'a decrement';
}
{
    my atomicint $n = 0;
    race for 1..1000 { $n ⚛+= 2 }
    is $n, 2000, 'an addition';
}
