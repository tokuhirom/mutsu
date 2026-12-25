unit module SpecTierImports;

our $calls = 0;
sub near-zero($x) is export { $x.abs < 1e-9 }
sub counted($x) is export { $calls++; $x + 1 }
sub calls is export { $calls }
sub early($x) is export { return -1 if $x < 0; $x * 2 }
sub dies-on-seven($x) is export { die "seven" if $x == 7; $x }

proto sub as-num(Numeric:D $n, |) is export {*}
multi sub as-num(Numeric:D $n, Num) { $n.Num }
multi sub as-num(Numeric:D $n, $p = Num) { $p.defined ?? $n.Num + $p !! $n.Num }

multi sub kind(Int $x) is export { "int" }
multi sub kind(Str $x) is export { "str" }
multi sub kind(Int $x where * > 100) is export { "big" }

# Hides the built-in for a program that imports it.
sub exp($x) is export(:shadow) { "mine $x" }
