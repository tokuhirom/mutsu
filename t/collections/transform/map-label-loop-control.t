use Test;

# `.map(&block, :label(L))` is the loop `L` for its block: a `next`, `last` or
# `redo` of the label is for the `.map`, not for the statement of that name.

plan 18;

my $after = 0;
L: for 1 {
    is-deeply (1, 2, 3).map({ last L if $_ == 2; $_ }, :label(L)).List, (1,), 'last';
    is-deeply (1, 2, 3).map({ next L if $_ == 2; $_ }, :label(L)).List, (1, 3), 'next';
    my $n = 0;
    is-deeply (1, 2, 3).map({ redo L if $n++ == 1; $_ }, :label(L)).List, (1, 2, 3), 'redo';
    is $n, 4, '... runs the block again';
    is-deeply (1, 2, 3, 4).map(-> $a, $b { next L if $a == 1; $a + $b }, :label(L)).List,
        (7,), 'a block of two parameters';
    is-deeply [1, 2, 3].map({ next L if $_ == 2; $_ }, :label(L)).List, (1, 3), 'an Array';
    is-deeply (1..*).map({ last L if $_ == 3; $_ }, :label(L)).eager.List, (1, 2), 'an endless Range';
    is-deeply {a => 1}.map({ next L; $_ }, :label(L)).List, (), 'a Hash';
    is-deeply 5.map({ next L; $_ }, :label(L)).List, (), 'one item';
    is-deeply (1, 2, 3).map({ last if $_ == 2; $_ }, :label(L)).List, (1,),
        'one without a label';
    sub leave { last L }
    is-deeply (1, 2, 3).map({ leave() if $_ == 2; $_ }, :label(L)).List, (1,),
        'from a routine the block calls';
    my @seen;
    for (1, 2, 3).map({ next L if $_ == 2; $_ }, :label(L)) { @seen.push: $_ }
    is-deeply @seen, [1, 3], 'a .map a `for` reads';
    @seen = ();
    (1, 2, 3).map({ next L if $_ == 2; @seen.push: $_ }, :label(L));
    is-deeply @seen, [1, 3], 'a sunk .map';
    $after++;
}
is $after, 1, 'the statement `L` ran to its end';

# Without the argument the label is the statement's.
$after = 0;
A: for 1 { (1, 2).map({ last A }).eager; $after++ }
is $after, 0, 'a .map without :label lets it pass';

# Another label passes the .map.
$after = 0;
M: for 1 {
    B: for 1 { (1, 2).map({ last M }, :label(B)).eager; $after++ }
    $after++;
}
is $after, 0, 'so does one with another label';

# A loop within the block is nearer.
$after = 0;
C: for 1 {
    my @got = (1, 2).map({ my $s = 0; for 1, 2, 3 { last if $_ == 2; $s += $_ }; $s }, :label(C));
    is-deeply @got, [1, 1], 'a plain `last` is for the loop within the block';
    @got = (1, 2).map({ for 1, 2 { next C if $_ == 2 }; 5 }, :label(C));
    is-deeply @got, [], 'the label reaches the .map from a loop within the block';
}
