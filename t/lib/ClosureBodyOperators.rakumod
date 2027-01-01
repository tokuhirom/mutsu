unit module ClosureBodyOperators;
class Pt is export { has $.v; method AT-KEY($k) { "$k$!v" }; method EXISTS-KEY($k) { $k eq 'a' } }
class Hollow is export { method defined { False } }
multi infix:<+>(Pt $a, Pt $b) is export { Pt.new(v => $a.v + $b.v) }
multi infix:<===>(Pt $a, Pt $b) is export { "same-{$a.v}-{$b.v}" }
