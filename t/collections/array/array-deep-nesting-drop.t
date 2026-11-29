use Test;

# Dropping a deeply nested structure releases it with bounded native depth:
# past a few hundred levels the release parks words on a work list that the
# outermost release drains (#11217). The drain is skipped when nothing is
# parked, so the list's bookkeeping must stay exact across repeated deep drops,
# drops that share inner levels, and drops on other threads.

plan 5;

sub nest(Int $depth) {
    my $v = [];
    $v = [$v] for ^$depth;
    $v
}

{
    my $a = nest(100_000);
    $a = Nil;
    pass 'a 100,000-deep array is released';
}

{
    my $a = nest(50_000);
    $a = Nil;
    my $b = nest(50_000);
    $b = Nil;
    pass 'a second deep drop after the first drained';
}

{
    my $inner = nest(20_000);
    my $outer = [$inner, nest(20_000)];
    $outer = Nil;
    my $depth = 0;
    my $cur = $inner;
    while $cur.elems { $cur = $cur[0]; $depth++ }
    is $depth, 20_000, 'a shared inner structure survives its container';
}

{
    my @r = (^4).map: { start { my $a = nest(30_000); $a = Nil; 1 } };
    is ([+] await @r), 4, 'deep drops on four threads';
}

{
    my @small;
    for ^1000 { my $x = [[[1, 2], [3]], { a => [4] }]; @small.push: $x[0][0][1] }
    is @small.sum, 2000, 'shallow drops are unaffected';
}
