unit module ImportedMultiLight;

my $scale = 10;

proto sub numerical(Numeric:D $n, |) is export {*}
multi sub numerical(Numeric:D $n, Num) { $n.Num }
multi sub numerical(Numeric:D $n, $working-precision = Num) {
    numerical($n, :$working-precision)
}
multi sub numerical(Numeric:D $n, :wprec(:$working-precision) = Num) {
    given $working-precision {
        when Rat { $n.Rat }
        when Num { $n.Num }
        default { $n }
    }
}

proto sub kind(|) is export {*}
multi sub kind(Int $x) { "int $x" }
multi sub kind(Str $x) { "str $x" }
multi sub kind(Int $x where * > 100) { "big " ~ callsame }

proto sub scaled(|) is export {*}
multi sub scaled(Int $x) { $x * $scale }
multi sub scaled(Str $x) { $x x 2 }

proto sub again(|) is export {*}
multi sub again(Int $x) { samewith(~$x) }
multi sub again(Str $x) { "s:$x" }

proto sub nexted(|) is export {*}
multi sub nexted(Int $x) { "int>" ~ callsame }
multi sub nexted(Numeric $x) { "num" }
