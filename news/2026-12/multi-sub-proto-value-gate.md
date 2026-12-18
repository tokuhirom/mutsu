# A `UInt:D` proto in front of a multi no longer re-ranks every call

A `{*}` proto whose own parameters read a value (`proto sub ct(UInt:D $k, Numeric:D $x) {*}`, the
shape `Math::Polynomial::Chebyshev` uses) kept its calls on the generic path, which matched the
proto's signature and ranked the candidates again each time. When the proto's value checks are
integer comparisons (`UInt`, or a subset of one comparison), the cached winner now carries them and
runs them per call, so later calls with the same argument types go straight to the winner. One such
call costs 15.7k instructions, down from 28.5k.
