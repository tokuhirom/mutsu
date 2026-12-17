# A class with a `DESTROY` anywhere makes the number of objects built
# observable, so no loop kernel replaces a construction (ADR-22539 D1).
class Point {
    has $.x;
    has $.y;
    method len2()     { $.x * $.x + $.y * $.y }
    method shift($d)  { Point.new(x => $.x + $d, y => $.y - $d) }
}
class Tracked { submethod DESTROY() { } }
my $acc = 0;
for 1 .. 4_000 -> $i {
    my $p = Point.new(x => $i % 100, y => $i % 37);
    $acc += $p.shift(1).len2;
}
say "destroy=$acc";
