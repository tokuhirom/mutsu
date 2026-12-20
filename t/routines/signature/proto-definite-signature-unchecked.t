# A trivial proto whose every constraint is definite (`Int:D`, `UInt:D`)
# lets a candidate through even when the proto's own signature does not
# match. When that signature runs no code, the call skips matching it; a
# signature with a `where` or a user subset is still matched, so a check
# that dies keeps dying.
use Test;

plan 9;

proto sub cheb(UInt:D $k, $x, :$type, :$method) {*}
multi sub cheb(UInt:D $k, $x, Str:D :$type = 'T', :$method is copy = Whatever) {
    "$k $x $type {$method.^name}"
}
is cheb(3, 0.5e0, type => 'U'), '3 0.5 U Whatever', 'named args reach the candidate';
is cheb(2, 1, :method<trig>), '2 1 T Str', 'default and named';
is (^100).map({ cheb($_, 0) }).elems, 100, 'repeated calls';
dies-ok { cheb(-1, 0) }, 'negative k binds nowhere';

# Rakudo lets a definite proto pass a candidate of another type.
proto sub other(Int:D $x) {*}
multi sub other(Complex:D $x) { 'complex' }
multi sub other(Int:D $x) { 'int' }
is other(1), 'int', 'definite proto, matching candidate';
is other(1+2i), 'complex', 'definite proto passes a non-matching argument to a candidate';

# A proto `where` still runs, and its death still surfaces.
proto sub guarded(Int:D $x where { $x < 10 or die "too big" }) {*}
multi sub guarded(Int:D $x) { $x * 2 }
is guarded(3), 6, 'guarded proto passes';
dies-ok { guarded(30) }, 'dying proto where clause still dies';

# A user subset in the proto is still checked.
subset Small of Int where * < 5;
proto sub sm(Small:D $x) {*}
multi sub sm(Int:D $x) { "int $x" }
is sm(2), 'int 2', 'user-subset proto passes';
