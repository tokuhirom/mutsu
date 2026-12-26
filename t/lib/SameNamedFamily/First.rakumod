unit module SameNamedFamily::First;

multi sub fampick(Int:D $a) is export { "first $a" }
multi sub fampick(Str:D $a) is export { 'first str' }
sub first-calls($a) is export { fampick($a) }
sub first-frame-calls($a) is export { my $frame = callframe; fampick($a) }
sub first-family is export { &fampick }
