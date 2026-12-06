use Test;

# Reduced from Search::Dict's two lookup loops.
my @seen;
for ^3 -> $i {
    state $found = 0;
    ++$found;
    LAST { @seen.push($found) }
}
for ^2 -> $i {
    state $found = 0;
    LAST { @seen.push($found) }
}
is-deeply @seen, [3, 0], 'sibling LAST phasers read their own state';

my $count = 99;
for ^3 {
    state $count = 0;
    ++$count;
    last if $count == 2;
    LAST { @seen.push($count) }
}
is @seen[*-1], 2, 'an early exit retains the loop state for LAST';
is $count, 99, 'the enclosing binding is restored after LAST';

my @items = <outer>;
for ^2 {
    state @items;
    @items.push($_);
    LAST { @seen.push(@items.join(',')) }
}
is @seen[*-1], '0,1', 'an aggregate state binding survives until LAST';
is-deeply @items, ['outer'], 'the enclosing aggregate is restored';

my @values = do for ^2 {
    LAST { }
    state $tail = 7;
};
is-deeply @values, [7, 7], 'capturing the state preserves the loop body value';

done-testing;
