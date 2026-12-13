use Test;

# A bare multi call whose dispatch plan picks no winner falls back to an
# arity-only lookup only when the name has neither multi candidates nor a
# proto. Pin each side of that decision: plain candidates, a top-level proto,
# and a proto declared inside a package.

my $str = 'x';

plan 7;

multi sub only-int(Int $x) { "int $x" }
is only-int(3), 'int 3', 'a matching candidate wins';
throws-like { only-int($str) }, X::Multi::NoMatch,
    'candidates that do not match do not fall back to arity-only';
throws-like { only-int($str) }, X::Multi::NoMatch,
    'the second no-winner call refuses the same way';

proto sub with-proto(|) {*}
multi sub with-proto(Int $x) { "proto int $x" }
is with-proto(4), 'proto int 4', 'a proto with a matching candidate dispatches';
throws-like { with-proto($str) }, X::Multi::NoMatch,
    'a proto with no matching candidate refuses';

package P {
    proto sub scoped(|) is export {*}
    multi sub scoped(Int $x) is export { "P $x" }
    our sub call-it($v) { scoped($v) }
}
is P::call-it(5), 'P 5', 'a proto inside a package dispatches there';
throws-like { P::call-it($str) }, X::Multi::NoMatch,
    'and refuses a non-matching argument there too';
