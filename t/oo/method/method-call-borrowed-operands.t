use Test;

# ADR-19599 D1: a method call whose receiver and arguments are plain local
# variables runs a kernel or a generated-accessor answer on the slots
# themselves. The answers, and the variables, must be exactly what the
# cloning call gives. Every call runs in a loop so the site cache, the
# kernels and the JIT are all warm.

plan 12;

class Point {
    has $.x;
    has $.y;
    method dist2(Point $o) { ($!x - $o.x) ** 2 + ($!y - $o.y) ** 2 }
    method sum() { $!x + $!y }
    method label() { $.x ~ "," ~ $.y }
}

class Point3 is Point {
    has $.z;
    method sum() { $.x + $.y + $!z }
}

{
    my $a = Point.new(x => 1, y => 2);
    my $total = 0;
    for ^200 {
        my $b = Point.new(x => $_, y => 2 * $_);
        $total += $a.dist2($b);
    }
    is $total, (^200).map({ ($_ - 1) ** 2 + (2 * $_ - 2) ** 2 }).sum,
        'a kernel on a borrowed receiver and argument answers as before';
    is $a.x, 1, 'the receiver variable still holds its object after the calls';
}

{
    my $p = Point.new(x => 3, y => 4);
    my $s = 0;
    $s += $p.dist2($p) for ^100;
    is $s, 0, 'the same variable as receiver and argument';
    is $p.sum, 7, 'and the variable is intact';
}

{
    my $p = Point.new(x => 5, y => 6);
    my @xs;
    @xs.push($p.x) for ^100;
    is @xs.sum, 500, 'a generated accessor on a borrowed receiver';
    my @labels;
    @labels.push($p.label) for ^50;
    is @labels[49], '5,6', 'a concatenating kernel on a borrowed receiver';
}

{
    my @shapes = Point.new(x => 1, y => 1), Point3.new(x => 1, y => 1, z => 1);
    my $t = 0;
    for ^100 {
        my $s = @shapes[$_ % 2];
        $t += $s.sum;
    }
    is $t, 50 * 2 + 50 * 3, 'a polymorphic site answers per receiver class';
}

{
    my $p = Point.new(x => 1, y => 1);
    my $q = Point.new(x => 4, y => 5);
    my $last;
    for ^100 {
        $last = $p.dist2($q);
        $p = $q if $_ == 50;
    }
    is $last, 0, 'a receiver variable rebound between calls is read afresh';
}

{
    my $p = Point.new(x => 7, y => 8);
    my &peek = { $p.x };
    my $s = 0;
    $s += $p.sum for ^100;
    is $s, 1500, 'a receiver captured by a closure';
    is peek(), 7, 'and the closure still sees it';
}

{
    my $p = Point.new(x => 2, y => 3);
    my $before = 0;
    $before += $p.sum for ^50;
    Point.^find_method('sum').wrap(-> $self { callsame() * 10 });
    my $after = 0;
    $after += $p.sum for ^50;
    is $before, 250, 'before a wrap';
    is $after, 2500, 'a wrap after the site warmed is honoured';
}
