# Loops that call methods on scalar-replaced objects, and on the objects a
# method constructs (ADR-22539), each printed as `name=answer`. Run by
# t/oo/method/loop-kernel-constructing-method.t with kernels on, off and with
# the JIT off: the three transcripts must agree.

class Point {
    has $.x;
    has $.y;
    method len2()     { $.x * $.x + $.y * $.y }
    method sum()      { $.x + $.y }
    method shift($d)  { Point.new(x => $.x + $d, y => $.y - $d) }
    method scale($k)  { Point.new(x => $.x * $k, y => $.y * $k) }
    method add($d)    { $!x + $d }
}

# Raku++'s `objects` kernel.
{
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i % 100, y => $i % 37);
        $acc += $p.shift(1).len2;
    }
    say "objects=$acc";
}

# A chain: each constructing call consumes the previous temporary.
{
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i % 50, y => $i % 7);
        $acc += $p.shift(1).scale(3).shift(-2).sum;
    }
    say "chain=$acc";
}

# An `Int` argument from a variable, and a plain method with an argument.
{
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i % 10, y => 2);
        $acc += $p.add(1) + $p.scale($i % 3).x;
    }
    say "args=$acc";
}

# `Num` attributes and a `Num` argument.
{
    my $acc = 0e0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i * 0.5e0, y => 1.25e0);
        $acc += $p.scale(2e0).sum;
    }
    say "num=$acc";
}

# An overflow inside the inlined constructing method (`$.x + $d` past
# 2**63): the iteration bails to the generic path, which builds a big `Int`.
{
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => 9223372036854775800 + ($i % 7), y => 1);
        $acc += $p.shift(2).sum % 1000;
    }
    say "overflow=$acc";
}

# Escaping uses decline: a store into another variable, a push.
{
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i % 9, y => 1);
        my $q = $p.shift(1);
        $acc += $q.sum;
    }
    my @kept;
    for 1 .. 4_000 -> $i {
        my $p = Point.new(x => $i % 9, y => 1);
        @kept.push($p.shift(1)) if $i %% 1000;
    }
    say "escape=$acc,", @kept.map(*.sum).join(",");
}

# A class whose construction runs code (`TWEAK`) is not replaced.
{
    my $built = 0;
    my class Counted {
        has $.x;
        submethod TWEAK() { $built++ }
        method bump($d) { Counted.new(x => $.x + $d) }
    }
    my $acc = 0;
    for 1 .. 4_000 -> $i {
        my $c = Counted.new(x => $i % 5);
        $acc += $c.bump(2).x;
    }
    say "tweak=$acc,$built";
}
