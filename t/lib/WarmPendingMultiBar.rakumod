unit module WarmPendingMultiBar;

sub warm-foo(Str $a) is export { "foo $a" }

multi sub bar(Str $a) is export { "sub bar $a" }
