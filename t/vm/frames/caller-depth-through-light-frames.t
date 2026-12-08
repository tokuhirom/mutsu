use Test;

# A routine on a light call path is still a frame to a caller-frame reader
# (`CALLER::CALLER::`, `callframe(n)`) in code it calls: the depth counts it,
# as on the full call path.

plan 5;

sub run-it(&c) { c() }
sub outer-x($n) { my $x is dynamic = 7; run-it({ $CALLER::CALLER::x }) }
is outer-x(1), 7, 'CALLER::CALLER:: from a block reaches the frame past the code-calling routine';

sub f1($f) { my $x is dynamic = 90; $f() }
sub f2($f) { my $x is dynamic = 91; f1($f) }
is f2({ $CALLER::CALLER::x }), 91, 'depth 2 through two light routines';
is f1({ $CALLER::x }), 90, 'depth 1 is the immediate caller';

sub frame-name($n) { callframe(2).code.name }
sub m1($n) { frame-name($n) }
sub m2($n) { m1($n) }
is m2(1), 'm2', 'callframe(2) counts a light routine';

sub g { $CALLER::CALLER::x }
sub n1($n) { g() }
sub n2($n) { my $x is dynamic = 93; n1($n) }
is n2(1), 93, 'a named routine reads two frames out';
