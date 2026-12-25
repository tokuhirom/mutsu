use Test;

# A `take` in a routine called from a gather body. A lazy pull suspends in the
# callee and rebuilds its frame on the next one (#23779). Every gather below is
# finite; `gather-suspends-in-callee.t` has the endless ones.

plan 6;

sub trip($n) { for 1..2 -> \a { take a * $n } }
sub trip-sigilless(\N) { for 1..3 -> \a { take a * N } }

{
    my @a = gather trip(5);
    is-deeply @a, [5, 10], 'assignment materializes takes from a called sub';
}
{
    my @got;
    for gather trip(5) { @got.push($_) }
    is-deeply @got, [5, 10], 'statement for iterates takes from a called sub';
}
{
    my $s := gather trip(7);
    is "$s[0] $s[1]", '7 14', 'indexed access pulls takes from a called sub';
}
{
    my @a = gather trip-sigilless(10);
    is-deeply @a, [10, 20, 30], 'sigilless-param callee takes materialize';
}
{
    # The advent2012-day04.t problem-9 shape: nested gather, the inner one
    # over a sub call, consumed by a statement-modifier for.
    my @r = gather {
        sub triplets(\N) {
            for 1..3 -> \a {
                take $(a, a + N);
            }
        }
        take .list[1] for gather triplets(10);
    };
    is-deeply @r, [11, 12, 13], 'nested gather over a called sub';
}
{
    # A take at the gather body's own depth still suspends lazily: the
    # infinite gather below must terminate via the bounded slice.
    my $inf := gather { my $i = 0; loop { take ++$i } };
    is-deeply $inf[^3].list, (1, 2, 3), 'own-frame takes stay lazily suspendable';
}
