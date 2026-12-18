use Test;

# A multi call whose winner the registry resolves (not one in the caller's own
# compiled table) is cached by argument types after its first call, and the
# next call with the same types goes straight to the winner (#22600). The
# cache must keep every dispatch answer the uncached path gives.

plan 18;

multi sub b(Int $k, Numeric $x) { "int:" ~ ($k + $x) }
multi sub b(Str $k, Numeric $x) { "str:" ~ $k ~ $x }

{
    my @got;
    my int $i = 0;
    while $i < 6 {
        @got.push: b($i %% 2 ?? $i !! "s$i", 1);
        $i = $i + 1;
    }
    is @got.join(","), "int:1,str:s11,int:3,str:s31,int:5,str:s51",
        'one call site alternating argument types reaches each candidate';
}

{
    my $s = 0;
    my int $i = 0;
    while $i < 300 { $s = $s + b($i, 1).substr(4); $i = $i + 1 }
    is $s, 45150, 'a native int variable argument keeps its winner over many calls';
}

multi sub n(Int $x) { "int(" ~ callsame() ~ ")" }
multi sub n(Numeric $x) { "num" }
{
    my @got = (^3).map({ my $v = $_; n($v) });
    is @got.join(","), "int(num),int(num),int(num)", 'callsame from a cached winner reaches the next candidate';
}

multi sub f(Int $x) { $x <= 0 ?? 0 !! $x + samewith($x - 1) }
multi sub f(Str $x) { samewith($x.chars) }
{
    my @got;
    for ^3 -> $k { @got.push: f($k + 3) }
    is @got.join(","), "6,10,15", 'samewith from a cached winner re-dispatches';
    is f("abcd"), 10, 'samewith across candidates from a cached winner';
}

multi sub w(Int $x) { $x * 2 }
{
    my @got;
    for ^3 -> $k { @got.push: w($k) }
    &w.wrap(-> |c { 100 + callsame });
    for ^3 -> $k { @got.push: w($k) }
    is @got.join(","), "0,2,4,100,102,104", 'a wrap added after the winner was cached runs';
}

{
    multi sub b(Int $k, Int $x) { "inner:" ~ ($k * $x) }
    my @got;
    for ^3 -> $k { @got.push: b($k, 2) }
    is @got.join(","), "inner:0,inner:2,inner:4", 'an inner scope candidate wins over the cached outer winner';
}

proto sub p(Int:D $k, Numeric:D $x) {*}
multi sub p(Int:D $k, Numeric:D $x) { $k + $x }
{
    my @got;
    for ^3 -> $k { @got.push: p($k, 1) }
    is @got.join(","), "1,2,3", 'a proto-gated winner is reused for the same argument types';
    my $int = Int;
    dies-ok { p($int, 1) }, 'a type object argument still fails the proto gate after caching';
}

proto sub q(Int $k) {*}
multi sub q(Int $k) { "int" }
multi sub q(Str $k) { "str" }
{
    my @got;
    for ^3 -> $k { @got.push: q($k) }
    is @got.join(","), "int,int,int", 'a proto with a nominal gate dispatches through the cache';
    my $str = "x";
    is q($str), "str", 'a later argument type re-dispatches past the cached winner, as in rakudo';
}

multi sub u(UInt:D $k) { "uint" }
multi sub u(Int:D $k) { "int" }
{
    my @got;
    for -2..2 -> $k { @got.push: u($k) }
    for 2...-2 -> $k { @got.push: u($k) }
    is @got.join(","), "int,int,uint,uint,uint,uint,uint,uint,int,int",
        'a UInt candidate is re-checked on each call through the cached plan';
}

multi sub v(Int $k where * > 10) { "big" }
multi sub v(Int $k) { "small" }
{
    my @got;
    for 9..12 -> $k { @got.push: v($k) }
    is @got.join(","), "small,small,big,big", 'a where candidate picks per value through the cached plan';
}

proto sub g(UInt:D $k) {*}
multi sub g(UInt:D $k) { "g$k" }
{
    my @got;
    for ^3 -> $k { @got.push: g($k) }
    is @got.join(","), "g0,g1,g2", 'a UInt:D proto gate is checked per call through the cache';
    my $neg = -1;
    dies-ok { g($neg) }, 'a value the UInt:D proto refuses still dies after caching';
}

proto sub nd($k, $x, :$m = 1) {*}
multi sub nd(Int $k, $x, :$m = 1) { "i" ~ ($k + $x * $m) }
multi sub nd(Str $k, $x, :$m is copy = 2) { $m++; "s" ~ $k ~ $m }
{
    my @got;
    for ^3 -> $k { @got.push: nd($k, 1) }
    @got.push: nd("a", 1);
    @got.push: nd(1, 1, :m(5));
    @got.push: nd("a", 1, :m(7));
    @got.push: nd(2, 1);
    is @got.join(","), "i1,i2,i3,sa3,i6,sa8,i3",
        'a winner with a named default is reused and still binds defaults and named arguments';
}

multi sub nm(Int $k, Str:D :$type = 'T', :$method is copy = Whatever) {
    $method = 'auto' if $method ~~ Whatever;
    "$k/$type/$method"
}
multi sub nm(Str $k) { "str" }
{
    my @got;
    for ^3 -> $k { @got.push: nm($k) }
    @got.push: nm(5, :type<U>);
    @got.push: nm(6, :method<trig>);
    @got.push: nm("x");
    @got.push: nm(7);
    is @got.join(","), "0/T/auto,1/T/auto,2/T/auto,5/U/auto,6/T/trig,str,7/T/auto",
        'named defaults (typed, is copy, Whatever) are filled for calls passing none';
    my $two = 2;
    dies-ok { nm(1, $two) }, 'a surplus positional still dies';
}
