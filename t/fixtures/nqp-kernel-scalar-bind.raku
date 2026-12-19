# Shapes of `$t := $u` and `$t := <constant>` inside loops a kernel may take
# (ADR-9291 D7): t/vm/nqp-kernel-scalar-bind.t runs this file with loop
# kernels on and off and compares both with rakudo's answers.
use nqp;

my $tag = 'outer';

# After the loop both names share one container.
sub share(int $n) {
    my int $i = 0;
    my $t;
    my $u = 7;
    while $i < $n { $t := $u; $i = $i + 1 }
    $u = 9;
    my $seen = $t;
    $t = 3;
    "$tag $seen $u"
}
my $r;
$r = share(1000) for ^20;
say $r;

# The nqp-shaped form.
sub nqp-share(int $n) {
    my int $i = 0;
    my $t;
    my $u = 'x';
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t := $u),
        ($i = nqp::add_i($i, 1))));
    $u = 'y';
    "$tag $t"
}
$r = nqp-share(1000) for ^20;
say $r;

# A constant bind leaves the target immutable.
sub const-bind(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := 5; $i = $i + 1 }
    my $died = (try { $t = 6; 1 }) ?? 'assigned' !! 'died';
    "$tag $t $died"
}
$r = const-bind(1000) for ^20;
say $r;

sub str-bind(int $n) {
    my int $i = 0;
    my $t;
    while $i < $n { $t := 'abc'; $i = $i + 1 }
    "$tag $t"
}
$r = str-bind(1000) for ^20;
say $r;

# A loop that runs no iteration binds nothing.
sub no-iteration(int $n) {
    my int $i = 0;
    my $t;
    my $u = 1;
    while $i < $n { $t := $u; $i = $i + 1 }
    "$tag {$t.defined}"
}
$r = no-iteration(1000) for ^20;
say $r;
say no-iteration(0);

# Two binds of one target alternate: never settled.
sub alternate(int $n) {
    my int $i = 0;
    my $t;
    my $u = 1;
    my $v = 2;
    while $i < $n {
        if $i % 2 { $t := $u } else { $t := $v }
        $i = $i + 1
    }
    "$tag $t"
}
$r = alternate(1001) for ^20;
say $r;

# An Int overflow after the bind bails its iteration, which reruns the bind
# on the generic path.
sub overflow(int $n) {
    my int $i = 0;
    my $t;
    my $u = 4;
    my $big = 9223372036854775000;
    while $i < $n { $t := $u; $big = $big + 1; $i = $i + 1 }
    $u = 5;
    "$tag $t $big"
}
$r = overflow(1000) for ^20;
say $r;

# A closure made before the loop sees the rebound target.
sub captured(int $n) {
    my int $i = 0;
    my $t = 0;
    my &peek = { $t };
    my $u = 11;
    while $i < $n { $t := $u; $i = $i + 1 }
    $u = 12;
    "$tag {peek()}"
}
$r = captured(1000) for ^20;
say $r;
