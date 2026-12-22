unit module SameNamedFamily::Second;

multi sub fampick(Int:D $a) is export { "second $a" }
multi sub fampick(Str:D $a) is export { 'second str' }
sub second-calls($a) is export { fampick($a) }
sub second-maps(*@a) is export { @a.map({ fampick($_) }).join(',') }
sub second-family is export { &fampick }
class SecondCaller is export { method m($a) { fampick($a) } }
