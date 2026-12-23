use Test;

# A `.map` whose block reads its implicit topic runs as light closure calls
# (ADR-23196 C3), and a store past the end of an array opens a gap in place.
plan 46;

my @k = 1..10;
my $c = 2.5;
my %h = a => 1, b => 2;

# Loops run more than once, so a remembered verdict is used as well.
for ^3 -> $round {
    is (2..5).map({ @k[$_] // 0 }).join(','), '3,4,5,6', "captured array ($round)";
    is (8..11).map({ @k[$_] // 0 }).join(','), '9,10,0,0', "default past the end ($round)";
    is (1.5, 2.5).map({ $_ * $c }).join(','), '3.75,6.25', "captured scalar ($round)";
    is <a b c>.map({ %h{$_} // 'none' }).join(','), '1,2,none', "captured hash ($round)";
    is <a b>.map({ $_ ~ '!' }).join(','), 'a!,b!', "no capture ($round)";
}

# Mixed elements: the loop goes on where the light call stops.
is (1.5, 'x', 2, Pair.new('a', 1), 3).map({ $_ ~ $c }).elems, 5, 'mixed elements, all mapped';
is (1.5, (a => 1), 2.5).map({ $_ ~ '|' }).join(' '), "1.5| a\t1| 2.5|", 'a Pair in the middle';
is ((1, 2), (3, 4)).map({ $_[1] * $c }).join(','), '5,10', 'list elements';
is ([1, 2], [3, 4]).map({ $_ ~ $c }).join(','), '1 22.5,3 42.5', 'array elements';
is ({ a => 1 }, { a => 2 }).map({ $_<a> * $c }).join(','), '2.5,5', 'hash elements';
is (1, any(2, 3)).map({ ($_ == 2).Bool ~ $c }).join(','), 'False2.5,True2.5', 'a Junction element';

# The caller's topic stays its own.
for 'outer' {
    my @r = (1.5, 2.5).map({ $_ + $c });
    is $_, 'outer', 'the caller topic is untouched';
    is @r.join(','), '4,5', 'the block saw its own topic';
}
{
    my @a = 1.5, 2.5;
    my @r;
    for @a { @r.push: (1, 2).map({ $_ * $c }).join('+') ~ ":$_" }
    is @r.join(' '), '2.5+5:1.5 2.5+5:2.5', 'a map inside a `for @a`';
}

# Writes and containers.
{
    my @a = 1, 2, 3;
    @a.map({ $_ *= 2 }).sink;
    is @a.join(','), '2,4,6', 'a block that writes its topic';
    my @idx = 0, 2;
    $_ = 9 for @idx.map({ @a[$_] });
    is @a.join(','), '9,4,9', 'a tail subscript returns the element';
    my @b = 1, 2;
    my $yes = True;
    $_ = 0 for (0, 1).map({ $yes ?? @b[$_] !! 0 });
    is @b.join(','), '0,0', 'a subscript that ends a branch, too';
}

# Control flow, state and laziness.
is (1..5).map({ next if $_ == 3; $_ * $c }).join(','), '2.5,5,10,12.5', 'next';
is (1..5).map({ last if $_ == 3; $_ * $c }).join(','), '2.5,5', 'last';
{
    my $s = (1..Inf).map({ $_ * $c });
    is $s[^3].join(','), '2.5,5,7.5', 'an infinite source';
    my $n = 0;
    my \seq = (1.5, 2.5, 3.5).map({ $_ + $c });
    for seq { $n += $_ }
    is $n, 15, 'pulled one at a time by a `for`';
}
{
    my $total = 0;
    $total += $_ for (1.5, 2.5).map({ $_ + $total });
    is $total, 5.5, 'a capture that changes between pulls';
}
is ().map({ @k[$_] // 0 }).elems, 0, 'an empty source';
is (1.5, 2.5, 3.5).map({ $_ + $c }).map({ $_ * $c }).join(','), '10,12.5,15', 'chained maps';
{
    my $died = 0;
    my \lazy-seq = (1, 2, 3).map({ die 'x' if $_ == 2; $_ + $c });
    my @got;
    try { for lazy-seq { @got.push: $_ }; CATCH { default { $died++ } } }
    is $died, 1, 'an element the block dies on';
    is @got.join(','), '3.5', 'and what came before it';
}
{
    class Str-er { has $.v; method Str { "<$!v>" } }
    is (Str-er.new(v => 1), Str-er.new(v => 2)).map({ $_ ~ $c }).join(','), '<1>2.5,<2>2.5', 'objects';
}
{
    sub nested(@x) { @x.map({ (1, 2).map({ $_ * $c }).sum + $_ }).join(',') }
    is nested([1.5, 2.5]), '9,10', 'nested blocks';
}

# Stores past the end.
{
    my @p;
    @p[3] = 'd';
    is @p.elems, 4, 'elems after a gap';
    is-deeply @p[1], Any, 'a gap reads Any';
    nok @p[1]:exists, 'a gap does not exist';
    ok @p[3]:exists, 'the stored element does';
    @p[1] = 'b';
    ok @p[1]:exists, 'a filled gap exists';
    my @q = @p;
    is @q.map({ $_ // '-' }).join(','), '-,b,-,d', 'a copy with holes';
    my Int @t;
    @t[2] = 7;
    is-deeply @t[0], Int, 'a typed gap reads the type object';
    my @d is default(5);
    @d[2] = 1;
    is @d[0], 5, 'a gap of an array with a default';
}
