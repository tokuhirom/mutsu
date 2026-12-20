# Shapes for t/vm/nqp-kernel-create-trir.t: subs whose `nqp::` loop creates
# an object with `nqp::create(C)` and that read no outer variable, so TRIR
# would take them if it did not leave such loops to loop kernels.
use nqp;

class P { has $!a; has int $!b }

# `$t = nqp::create(P)`: a value slot (ADR-9291 K7).
sub assign(int $n) {
    my int $i = 0;
    my $t;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::create(P)),
        ($i = nqp::add_i($i, 1))));
    $t.^name ~ ' ' ~ $i
}
say assign(1000);

# `$t := nqp::create(P)` with a bound attribute: a scalar-replaced object
# (ADR-9291 K3), built once at the exit.
sub bind(int $n) {
    my int $i = 0;
    my $t;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t := nqp::create(P)),
        nqp::bindattr_i($t, P, '$!b', nqp::add_i($i, 0)),
        ($i = nqp::add_i($i, 1))));
    nqp::getattr_i($t, P, '$!b')
}
say bind(1000);

# No iteration: the slot keeps what it held.
sub none(int $n) {
    my int $i = 0;
    my $t = 'before';
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::create(P)),
        ($i = nqp::add_i($i, 1))));
    $t
}
say none(0);
