use Test;

# Multi candidates mixing a positional subset (`UInt:D $k`) with named
# parameters and `is copy` are chosen once per argument-type key; the subset's
# value check still runs on every call.

plan 32;

subset Small of Int where * < 10;

proto sub f(|) {*}
multi sub f(UInt:D $k, $x, :$m is copy = Whatever) { $m = 'set' if $m ~~ Whatever; "uint $k $x $m" }
multi sub f(Int:D $k, $x, :$m) { "int $k $x" }

# Same argument types every call; only the values differ.
is f(3, 1.5e0, m => 'a'), 'uint 3 1.5 a', 'a UInt value picks the UInt candidate';
is f(-3, 1.5e0, m => 'a'), 'int -3 1.5', 'a negative Int falls to the Int candidate';
is f(4, 2.5e0, m => 'b'), 'uint 4 2.5 b', 'the UInt candidate again';
is f(-1, 2.5e0, m => 'b'), 'int -1 2.5', 'and the Int one again';
is f(5, 1e0), 'uint 5 1 set', 'no named argument: is copy default';
is f(-5, 1e0), 'int -5 1', 'no named argument, negative';

# Named argument before the positionals: the subset still checks the right one.
is f(m => 'c', 7, 0e0), 'uint 7 0 c', 'named first, UInt';
is f(m => 'c', -7, 0e0), 'int -7 0', 'named first, negative';

proto sub g(|) {*}
multi sub g(Small:D $n, Str :$s = 'x') { "small $n $s" }
multi sub g(Int:D $n, Str :$s = 'x') { "int $n $s" }
for ^2 {
    is g(3, s => 'q'), 'small 3 q', "user subset accepts (pass $_)";
    is g(30, s => 'q'), 'int 30 q', "user subset refuses (pass $_)";
}

proto sub h(|) {*}
multi sub h(UInt:D $k, :$m is copy) { "only $k" }
is h(2, m => 1), 'only 2', 'single candidate accepts';
throws-like { h(-2, m => 1) }, X::Multi::NoMatch, 'single candidate refuses a negative';

# A lexical multi reached through a captured dispatcher.
my &cap = do {
    proto sub c(|) {*}
    multi sub c(UInt:D $k, :$t is copy = 'T') { "c $k $t" }
    multi sub c(Int:D $k, :$t) { "ci $k" }
    &c
};
is cap(1, t => 'U') ~ ' ' ~ cap(-1, t => 'U'), 'c 1 U ci -1', 'captured dispatcher splits too';

# A named subset parameter, with an alias.
proto sub n(|) {*}
multi sub n(UInt:D :degree(:$d)!, Numeric:D :arg(:$x)!, :$k is copy = Whatever) { "named $d $x" }
multi sub n(Int:D :degree(:$d)!, :arg(:$x)!, :$k) { "int $d $x" }
for ^2 {
    is n(:d(2), :x(0.5e0), :k(1)), 'named 2 0.5', "named UInt accepts (pass $_)";
    is n(:d(-2), :x(0.5e0), :k(1)), 'int -2 0.5', "named UInt refuses (pass $_)";
    is n(:degree(3), :arg(1e0)), 'named 3 1', "alias spelling (pass $_)";
    is n(:degree(-3), :arg(1e0)), 'int -3 1', "alias spelling refuses (pass $_)";
}
is n(:d(1), :d(-1), :x(0e0)), 'int -1 0', 'the last of two same-named arguments is checked';


# A positional-subset candidate called with named arguments only lacks its
# required positionals: it fails nominally, and the named candidate's own
# subset is still checked per call (Math::Splines' b-spline-basis-value).
proto sub bv(|) {*}
multi sub bv(UInt:D $d, Numeric:D $x, :$k is copy = Whatever) { "pos $d $x" }
multi sub bv(UInt:D :degree(:$d)!, :$k is copy = Whatever, Numeric:D :arg(:argument(:$x))!) { "named $d $x" }
for ^2 {
    is bv(:d(3), :x(0.5e0), :k(1)), 'named 3 0.5', "named call picks the named candidate (pass $_)";
    is bv(3, 0.5e0), 'pos 3 0.5', "positional call picks the positional candidate (pass $_)";
    throws-like { bv(:d(-3), :x(0.5e0)) }, X::Multi::NoMatch, "named UInt still refuses (pass $_)";
    throws-like { bv(-3, 0.5e0) }, X::Multi::NoMatch, "positional UInt still refuses (pass $_)";
}
