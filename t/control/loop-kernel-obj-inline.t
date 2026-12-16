# A loop kernel reads accessors of objects created before the loop and inlines
# their small numeric methods (ADR-22416 E1). Each answer must match the
# generic path, including when a guard leaves the kernel part way through.
use Test;

plan 12;

class P {
    has $.x;
    has $.y;
    method norm2() { $!x * $!x + $!y * $!y }
    method dist(P $o) { (($!x - $o.x) ** 2 + ($!y - $o.y) ** 2).sqrt }
    method sum-to(P $o) { $!x + $o.x + $!y + $o.y }
}

{
    my $p = P.new(x => 3, y => 4);
    my $s = 0;
    for ^2000 { $s += $p.x + $_ }
    is $s, 2000 * 3 + (^2000).sum, 'an accessor read of a carried object';
}

{
    my $p = P.new(x => 3, y => 4);
    my $s = 0;
    for ^2000 { $s += $p.norm2 }
    is $s, 2000 * 25, 'a numeric method on a carried object';
}

{
    my $a = P.new(x => 1, y => 2);
    my $b = P.new(x => 4, y => 6);
    my $s = 0e0;
    for ^2000 { $s += $a.dist($b) }
    is-approx $s, 2000 * 5e0, 'a method taking a second carried object';
}

{
    my $a = P.new(x => 1, y => 2);
    my $b = P.new(x => 10, y => 20);
    my $s = 0;
    my $i = 0;
    while $i < 2000 { $s += $a.sum-to($b) + $i; $i++ }
    is $s, 2000 * 33 + (^2000).sum, 'a while loop';
}

{
    my $p = P.new(x => 1.5e0, y => 2e0);
    my $s = 0e0;
    for ^2000 { $s += $p.norm2 }
    is-approx $s, 2000 * 6.25e0, 'Num attributes';
}

{
    my $p = P.new(x => 2 ** 40, y => 0);
    my $s = 0;
    for ^2000 { $s += $p.norm2 }
    is $s, 2000 * 2 ** 80, 'an Int overflow leaves the kernel for a big integer';
}

{
    my $p = P.new(x => 1, y => 0);
    my $s = 0;
    for ^2000 { $s += $p.x; $p = P.new(x => 2, y => 0) if $_ == 999 }
    is $s, 1000 + 1000 * 2, 'a new object stored into the carried variable';
}

{
    my $p = P.new(x => 1, y => 2);
    my $s = 0;
    for ^2000 { $s += $p.norm2 }
    $p = P.new(x => "a", y => 2);
    my $r = try { for ^10 { $s += $p.norm2 }; 1 };
    nok $r, 'a string attribute still fails like the generic path';
}

{
    class Q { has $.v; method twice() { $!v * 2 } }
    my $q = Q.new(v => 5);
    my $s = 0;
    for ^2000 { $s += $q.twice }
    Q.^find_method('twice').wrap(-> $self { 100 });
    for ^10 { $s += $q.twice }
    is $s, 2000 * 10 + 1000, 'a wrap after the loop is honoured';
}

{
    class R { has $.v; method get() { $!v } }
    my $r = R.new(v => 1);
    my $s = 0;
    for ^2000 { $s += $r.get; $r does role { method get() { 7 } } if $_ == 999 }
    is $s, 1000 + 1000 * 7, 'a role mixed into the object mid-loop is honoured';
}

{
    my $p = P.new(x => 3, y => 4);
    my @seen;
    for ^3 { @seen.push: $p.norm2 }
    is @seen, [25, 25, 25], 'a short loop';
}

{
    my class S { has $.v is rw; method get() { $!v } }
    my $o = S.new(v => 1);
    my $s = 0;
    for ^2000 { $s += $o.get; $o.v = 2 if $_ == 999 }
    is $s, 1000 + 2000, 'an attribute written in the loop is read afresh';
}
