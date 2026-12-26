unit module ImportedMultiNamed;

my $factor = 10;
sub helper($x) { $x * 100 }
my constant LIMIT = 7;

proto sub basis(|) is export {*}
multi sub basis(UInt:D $d, UInt:D $i, $x, :$knots is copy = Whatever) {
    return do given $x {
        when Numeric:D { value(:$d, :$i, :$x, :$knots) }
        when Whatever  { 'whatever' }
        default        { die 'third' }
    }
}
multi sub basis(UInt:D :degree(:$d)!, UInt:D :index(:$i)!, :arg(:argument(:$x))!, :$knots is copy = Whatever) {
    basis($d, $i, $x, :$knots)
}

proto sub value(|) is export {*}
multi sub value(UInt:D :degree(:$d)!, :$knots is copy = Whatever, UInt:D :index(:$i)!, Numeric:D :arg(:argument(:$x))!) {
    $knots = [1, 2] if $knots.isa(Whatever);
    return core($d, $knots, $i, $x);
}
sub core(UInt:D $d, @knots, UInt:D $i, Numeric:D $x) { "$d $i $x " ~ @knots.join(',') }

proto sub outer(|) is export {*}
multi sub outer(Int:D $x, :$plus = 0) { helper($x) + $plus + $factor }
multi sub outer(Str:D $x, :$plus = 0) { "$x$plus" ~ LIMIT }

proto sub grown(|) is export {*}
multi sub grown(@a, :$with) { @a.push($with); @a.elems }
multi sub grown(Int $n, :@to) { @to.push($n); @to.elems }

proto sub deferred(|) is export {*}
multi sub deferred(Int $x, :$tag = 'a') { "int$tag>" ~ callsame }
multi sub deferred(Numeric $x, :$tag = 'b') { "num$tag" }

proto sub twice(|) is export {*}
multi sub twice(Int $x, :$n!) { samewith("$x", n => $n + 1) }
multi sub twice(Str $x, :$n) { "s:$x:$n" }

proto sub rest(|) is export {*}
multi sub rest(Int $x, *%o) { %o.keys.sort.join(',') }

proto sub changes(|) is export {*}
multi sub changes(Int $x is rw, :$by = 1) { $x += $by }

proto sub closes(|) is export {*}
multi sub closes(Int $x, :$y = 2) { (1, 2).map({ $_ * $x + $y }).join(',') }

proto sub dynamic(|) is export {*}
multi sub dynamic(Int $x, :$y = 2) { $*DYN + $x + $y }
