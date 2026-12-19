unit module ImportedTypeOnlyMulti;

# A multi family like Math::NIntegrate's `numerical`: the winner takes a bare
# type with no target (#22860).
proto sub numerical(Numeric:D $n, |) is export {*}
multi sub numerical(Numeric:D $n, Num) { 'num:' ~ $n.Num }
multi sub numerical(Numeric:D $n, $working-precision = Num) { 'wp:' ~ numerical($n, :$working-precision) }
multi sub numerical(Numeric:D $n, :$working-precision = Num) { 'named:' ~ $n }

proto sub kind(|) is export {*}
multi sub kind(Int) { 'int' }
multi sub kind(Str) { 'str' }
multi sub kind(Mu $x) { 'mu' }
