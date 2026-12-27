use Test;

# A list of variables (`($p, $q)`), or an array a loop bound its topic to,
# holds containers; every routine reads the values in them.

plan 24;

{
    my @subs = { 1 }, { 2 };
    .() for @subs;
    is-deeply @subs».(), [1, 2], '».() after a loop over the callables';
    my $f = &uc;
    is-deeply ($f, &lc)».('aB'), ('AB', 'ab'), '».() on a list of variables';
}

{
    my @counters;
    for 1..2 { my $j = $_; @counters.push({ $j++; $j }) }
    my @both = @counters».(), @counters».();
    is-deeply @both, [[2, 3], [3, 4]], 'the results keep the values of their call';
}

{
    my ($p, $q) = (a => 1), (b => 2);
    is-deeply ($p, $q).invert.List, (1 => 'a', 2 => 'b'), '.invert';
    is 'abc'.trans(($p, $q)), '12c', '.trans';
    my @pairs = a => 'x', b => 'y';
    for @pairs <-> $pair { my $bound := $pair }
    is 'abc'.trans(@pairs), 'xyc', '.trans after a loop over the pairs';
    is-deeply @pairs.invert.List, ('x' => 'a', 'y' => 'b'), '.invert after it';
}

{
    my $p = {n => 2};
    my $q = {n => 1};
    for <Set Bag Mix SetHash BagHash MixHash> -> $type {
        is ($p, $q)."$type"().elems, 2, ".$type takes each hash of a variable as one item";
    }
    is set($p, $q).elems, 2, 'set() too';
    ok ($p (|) $q).elems == 1, 'an operand of (|) is still the list of its keys';
    ok ((($p,) (|) (1,)).elems == 2), 'an item of an operand is not';
    my %h = a => 1;
    is-deeply (%h, 'b').Set, <a b>.Set, 'a % variable is the list of its pairs';
}

{
    class Point { has $.x is rw; has $.fixed }
    my $p = Point.new(x => 1, fixed => 1);
    my $q = Point.new(x => 2, fixed => 2);
    ($p, $q)».x = 5, 6;
    is-deeply ($p.x, $q.x), (5, 6), 'an assignment to ».x reaches the attributes';
    my \points = ($p, $q);
    points».x = 7, 8;
    is-deeply ($p.x, $q.x), (7, 8), '... of a sigilless list';
    my $held = ($p, $q);
    $held».x = 9, 10;
    is-deeply ($p.x, $q.x), (9, 10), '... of a list in a scalar';
    throws-like { ($p, $q)».fixed = 3, 4 }, X::Assignment::RO, 'a read-only attribute refuses';
    my @points = $p, $q;
    @points».x = 1, 2;
    is-deeply ($p.x, $q.x), (9, 10), 'the results over an array are an array of their own';
}

{
    my @subs = { 1 }, { 2 };
    my @copy = @subs;
    $_ = { 9 } for @copy;
    is-deeply @subs».(), [1, 2], 'a copied array keeps its callables';
    is-deeply @copy».(), [9, 9], 'the replaced ones are called';
}
