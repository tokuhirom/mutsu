unit module ValueMulti;

my $calls = 0;
our sub calls { $calls }

proto sub basis(|) is export {*}
multi sub basis(UInt:D $d, UInt:D $i, $x, :$knots is copy = Whatever) {
    $calls++;
    "pos $d $i $x " ~ ($knots ~~ Whatever ?? '*' !! $knots.elems)
}
multi sub basis(UInt:D :degree(:$d)!, UInt:D :index(:$i)!, :$x = 0, :$knots is copy = Whatever) {
    "named $d $i $x " ~ ($knots ~~ Whatever ?? '*' !! $knots.elems)
}

proto sub grade(|) is export {*}
multi sub grade(Int $n where * > 9) { "high $n" }
multi sub grade(Int $n) { "low $n" }

proto sub fill(|) is export {*}
multi sub fill(UInt:D $n, :$into) { $into.push($n); $into.elems }

proto sub where-am-i(|) is export {*}
multi sub where-am-i(UInt:D $n) { callframe(1).line + 0 * $n }

sub use-it($n) is export { grade($n) ~ '/' ~ basis($n, 1, 2) }
