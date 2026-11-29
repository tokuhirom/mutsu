use Test;

# A topic `for` over a range literal reads `$_` from a mirror slot while the
# env's `_` stays bound per item (#19293). Every way the body can see the
# topic must agree.

plan 12;

class P { has $.x; method twice() { $!x * 2 } }

{
    my @seen;
    for ^3 { @seen.push(P.new(x => $_).twice) }
    is-deeply @seen, [0, 2, 4], 'a named argument from the topic';
}

{
    my @seen;
    for 1..3 { @seen.push("item $_") }
    is-deeply @seen, ['item 1', 'item 2', 'item 3'], 'the topic interpolated';
}

{
    my @seen;
    for 'a'..'c' { @seen.push(.uc) }
    is-deeply @seen, [<A B C>], 'a method call on the implicit topic';
}

{
    $_ = 'outer';
    for ^2 { }
    is $_, 'outer', 'the enclosing topic is back after the loop';
}

{
    my @seen;
    for ^2 { with 5 { @seen.push($_) } }
    is-deeply @seen, [5, 5], 'a nested with still rebinds the topic';
}

{
    my @seen;
    for ^2 { given $_ + 10 { @seen.push($_) } }
    is-deeply @seen, [10, 11], 'a nested given still rebinds the topic';
}

{
    my @c;
    for ^3 { @c.push({ $_ }) }
    is-deeply @c.map({ .() }).List, (0, 1, 2), 'a closure keeps the item it saw';
}

{
    my @c;
    for ^3 { my $v = $_; @c.push(-> { $v }) }
    is-deeply @c.map({ .() }).List, (0, 1, 2), 'a closure over a copy of each item';
}

{
    my $n = 0;
    for 1..^4 { $n += $_ }
    is $n, 6, 'an excluded-end range';
}

dies-ok { for ^2 { $_ = 1 } }, 'a range item stays readonly';

{
    my $r = 0;
    for 1..3 { LAST $r = $_; }
    is $r, 3, 'a LAST phaser reads the final item';
}

{
    my @seen;
    for 1..3 { NEXT @seen.push($_); }
    is-deeply @seen, [1, 2, 3], 'a NEXT phaser reads each item';
}
