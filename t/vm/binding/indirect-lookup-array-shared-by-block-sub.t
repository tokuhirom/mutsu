use v6;
use Test;

# A `sub` declared in a block shares the block's `@`/`%` variables it sees
# through a cell. An indirect lookup of such a variable by name (`::('@a')`)
# still yields the variable itself, so `for` iterates its elements rather
# than the whole array as one item. Every expectation is what rakudo prints.

plan 4;

{
    my @a = 1, 2;
    sub uses-it { @a.elems }
    uses-it();
    my @seen;
    for ::('@a') { @seen.push: $_ }
    is @seen.elems, 2, 'a captured array looked up by name iterates its elements';
}

{
    my %h = a => 1, b => 2;
    sub uses-h { %h.elems }
    uses-h();
    my @seen;
    for ::('%h') { @seen.push: $_ }
    is @seen.elems, 2, 'a captured hash looked up by name iterates its pairs';
}

{
    my @true  = (42,), (Str, 42);
    my @false = (), (Str,);
    sub show(@e) { @e.elems }
    for <true false> -> $which {
        my @seen;
        for ::("@$which") { @seen.push: show($_) }
        is @seen.join(','), $which eq 'true' ?? '1,2' !! '0,1',
            "a lookup built at run time iterates \@$which";
    }
}
