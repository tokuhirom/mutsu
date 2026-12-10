use Test;

# A mutable QuantHash's `.pairs` Pair and `.values` weight cell write into the
# container of the variable that holds the QuantHash, not into the variable by
# name (ADR-19693 stage 5). So the write reaches the variable from a closure
# that kept the Pair, from a method iterating an attribute, and from a sub
# iterating a captured outer variable.

plan 12;

{
    my $b = BagHash.new(<a a b>);
    for $b.pairs { .value = 5 if .key eq 'a' }
    is-deeply $b.sort.List, (a => 5, b => 1), '.pairs .value = N in a loop';
    for $b.pairs { .value = 0 if .key eq 'b' }
    is-deeply $b.sort.List, (a => 5,), 'a zero weight removes the key';
}

{
    my $b = BagHash.new(<a>);
    my $p = $b.pairs.first;
    $p.value = 7;
    is-deeply $b.sort.List, (a => 7,), 'a stored Pair writes after the loop';
}

{
    my $c = BagHash.new(<z>);
    my $pc = $c.pairs[0];
    my &set = { $pc.value = 3 };
    set();
    is-deeply $c.sort.List, (z => 3,), 'a closure that kept the Pair writes the variable';
    for $c.pairs { .value += 10 }
    is-deeply $c.sort.List, (z => 13,), 'a compound weight assignment follows it';
}

{
    my $s = SetHash.new(<p q>);
    sub g() { for $s.pairs { .value = False if .key eq 'p' } }
    g();
    is-deeply $s.keys.sort.List, ('q',), 'a sub writes a captured outer SetHash';
}

{
    sub f() { my $m = MixHash.new(<x y>); for $m.pairs { .value = 2.5 }; $m.sort.List }
    is-deeply f(), (x => 2.5, y => 2.5), 'a sub-local MixHash';
}

{
    class C {
        has $.bh = BagHash.new(<u>);
        method bump { for $!bh.pairs { .value = 6 } }
    }
    my $o = C.new;
    $o.bump;
    is-deeply $o.bh.sort.List, (u => 6,), 'a method writes through an attribute';
}

{
    my %h is BagHash = <k k l>;
    for %h.pairs { .value = 9 if .key eq 'k' }
    is-deeply %h.sort.List, (k => 9, l => 1), 'a %-sigiled BagHash';
}

{
    my $v = BagHash.new(<m m n>);
    $_ = 4 for $v.values;
    is-deeply $v.sort.List, (m => 4, n => 4), '.values assigns the weights';
    my @cells := $v.values.List;
    my &zero = { @cells[0] = 0 };
    zero();
    is $v.elems, 1, 'a .values cell kept by a closure removes its key';
}

{
    our $ob = BagHash.new(<w>);
    for $ob.pairs { .value = 2 }
    is-deeply $ob.sort.List, (w => 2,), 'an our-scoped BagHash';
}
