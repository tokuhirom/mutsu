# A loop kernel keeps an object the body constructs and only passes to
# inlined calls in registers instead of allocating it (ADR-22416 E2). Each
# answer must match the generic path, also when the kernel leaves part way.
use Test;

plan 13;

class P {
    has $.x;
    has $.y;
    method dist(P $o) { (($!x - $o.x) ** 2 + ($!y - $o.y) ** 2).sqrt }
    method sum() { $!x + $!y }
}

{
    my $a = P.new(x => 0, y => 0);
    my $s = 0e0;
    for ^2000 { my $b = P.new(x => $_, y => $_ * 2); $s += $a.dist($b) }
    is-approx $s, (^2000).map({ sqrt($_ ** 2 + ($_ * 2) ** 2) }).sum, 'a constructed argument';
}

{
    my $s = 0;
    for ^2000 { my $p = P.new(x => $_, y => 1); $s += $p.sum }
    is $s, (^2000).sum + 2000, 'a constructed receiver';
}

{
    my $s = 0;
    for ^2000 { my $p = P.new(x => $_, y => 3); $s += $p.x * $p.y }
    is $s, 3 * (^2000).sum, 'accessor reads of a constructed object';
}

{
    my $s = 0e0;
    for ^2000 { my $p = P.new(x => $_ + 0.5e0, y => 2); $s += $p.sum }
    is-approx $s, (^2000).map({ $_ + 2.5e0 }).sum, 'a Num lane';
}

{
    my $s = 0;
    my $i = 0;
    while $i < 2000 { my $p = P.new(x => $i, y => $i); $s += $p.sum; $i++ }
    is $s, 2 * (^2000).sum, 'a while loop';
}

{
    my $s = 0;
    for ^2000 { my $p = P.new(x => 2 ** 62, y => $_ * 4); $s += $p.sum }
    is $s, 2000 * 2 ** 62 + 4 * (^2000).sum, 'an Int overflow leaves the kernel for a big integer';
}

{
    my @kept;
    for ^2000 { my $p = P.new(x => $_, y => 0); @kept.push($p) if $_ %% 500 }
    is @kept.map(*.x), (0, 500, 1000, 1500), 'an object that escapes is built';
}

{
    my $n = 0;
    class D {
        has $.v;
        method get() { $!v }
        submethod DESTROY { $n++ }
    }
    my $s = 0;
    for ^2000 { my $d = D.new(v => $_); $s += $d.get }
    is $s, (^2000).sum, 'a class with DESTROY still answers';
}

{
    class B { has $.v; has @.log; method get() { $!v } }
    my $s = 0;
    for ^2000 { my $b = B.new(v => $_); $s += $b.get }
    is $s, (^2000).sum, 'a class with an attribute no argument sets';
}

{
    my $s = 0;
    my @seen;
    for ^2000 {
        my $p = P.new(x => $_, y => 1);
        $s += $p.sum;
        @seen.push($p.x) if $_ == 1999;
    }
    is $s, (^2000).sum + 2000, 'a sum next to a conditional escape';
    is @seen, [1999], 'the escaping read sees its own object';
}

{
    # An iteration that stores an element, updates a carried slot and builds
    # an object, then overflows: the rerun must leave what the generic loop
    # leaves.
    my @a = 0 xx 2000;
    my $s = 0;
    for ^2000 { my $p = P.new(x => 2 ** 62, y => $_); @a[$_] = $p.y; $s += $p.sum }
    is @a.sum, (^2000).sum, 'element stores of a bailed iteration';
    is $s, 2000 * 2 ** 62 + (^2000).sum, 'the carried sum of a bailed iteration';
}
