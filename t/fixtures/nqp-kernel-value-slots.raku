# Shapes of a scalar the loop only stores an object-valued nqp result into
# (ADR-9291 D9): t/vm/nqp-kernel-value-slots.t runs this file with loop
# kernels on and off and compares both with rakudo's answers.
use nqp;

my $tag = 'outer';

# `$t = nqp::hash()`: the slot holds the last iteration's storage.
sub fresh-hash(int $n) {
    my int $i = 0;
    my $t;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::hash()),
        ($i = nqp::add_i($i, 1))));
    "$tag {nqp::elems(nqp::decont($t))}"
}
my $r;
$r = fresh-hash(1000) for ^20;
say $r;

# Two runs leave two different storages.
sub hash-identity(int $n) {
    my int $i = 0;
    my $t;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::hash()),
        ($i = nqp::add_i($i, 1))));
    $t
}
my $a;
$a = hash-identity(1000) for ^20;
my $b = hash-identity(1000);
say "$tag {nqp::eqaddr($a, $b) ?? 'same' !! 'different'}";

# `$t = nqp::atkey($h, 'k')` on a present and on a missing key.
sub at-present(int $n) {
    my int $i = 0;
    my $t;
    my $h := nqp::hash('k', 'v');
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::atkey($h, 'k')),
        ($i = nqp::add_i($i, 1))));
    "$tag $t"
}
$r = at-present(1000) for ^20;
say $r;

sub at-missing(int $n) {
    my int $i = 0;
    my $t = 'before';
    my $h := nqp::hash('k', 'v');
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::atkey($h, 'nope')),
        ($i = nqp::add_i($i, 1))));
    "$tag {nqp::isconcrete(nqp::decont($t)) ?? "concrete" !! "absent"}"
}
$r = at-missing(1000) for ^20;
say $r;

# A loop that runs no iteration leaves the slot as it was.
sub no-iteration(int $n) {
    my int $i = 0;
    my $t = 'kept';
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::hash()),
        ($i = nqp::add_i($i, 1))));
    "$tag {$t ~~ Str ?? $t !! 'replaced'}"
}
$r = no-iteration(1000) for ^20;
say $r;
say no-iteration(0);

# An Int overflow after the store bails its iteration, which stores again
# on the generic path.
sub overflow(int $n) {
    my int $i = 0;
    my $t;
    my $h := nqp::hash('k', 42);
    my $big = 9223372036854775000;
    while $i < $n { $t = nqp::atkey($h, 'k'); $big = $big + 1; $i = $i + 1 }
    "$tag $t $big"
}
$r = overflow(1000) for ^20;
say $r;

# `last` out of the body after a store.
sub last-out(int $n) {
    my int $i = 0;
    my $t;
    my $h := nqp::hash('k', 7);
    while $i < $n { $t = nqp::atkey($h, 'k'); last if $i == 500; $i = $i + 1 }
    "$tag $t $i"
}
$r = last-out(1000) for ^20;
say $r;

# An exception after the store, caught after the loop; a LEAVE reads the slot.
sub thrown(int $n) {
    my int $i = 0;
    my $t = 'start';
    my $seen;
    my $h := nqp::hash('k', 'x');
    {
        LEAVE { $seen = $t }
        while $i < $n { $t = nqp::atkey($h, 'k'); die 'boom' if $i == 300; $i = $i + 1 }
        CATCH { default { } }
    }
    "$tag $t $seen $i"
}
$r = thrown(1000) for ^20;
say $r;

# A closure, an alias or `.VAR` of the slot keeps the loop off the value lane;
# the answers stay the interpreter's.
sub with-closure(int $n) {
    my int $i = 0;
    my $t;
    my &peek = { $t };
    my $h := nqp::hash('k', 'c');
    while $i < $n { $t = nqp::atkey($h, 'k'); $i = $i + 1 }
    "$tag {peek()}"
}
$r = with-closure(1000) for ^20;
say $r;

sub with-alias(int $n) {
    my int $i = 0;
    my $t;
    my $alias := $t;
    my $h := nqp::hash('k', 'd');
    while $i < $n { $t = nqp::atkey($h, 'k'); $i = $i + 1 }
    "$tag $alias"
}
$r = with-alias(1000) for ^20;
say $r;

sub with-var(int $n) {
    my int $i = 0;
    my $t;
    my $h := nqp::hash('k', 'e');
    while $i < $n { $t = nqp::atkey($h, 'k'); $i = $i + 1 }
    "$tag {$t.VAR.^name} $t"
}
$r = with-var(1000) for ^20;
say $r;

# `$t = nqp::create(C)` (ADR-9291 K7): a fresh plain instance per iteration;
# the slot keeps the last one, and two runs leave two different objects.
class P { has $!a; has int $!b; has @!c }
sub create-last(int $n) {
    my int $i = 0;
    my $t;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::create(P)),
        ($i = nqp::add_i($i, 1))));
    $t
}
my $c1;
$c1 = create-last(1000) for ^20;
my $c2 = create-last(1000);
say "$tag {$c1.^name} {nqp::eqaddr($c1, $c2) ?? 'same' !! 'different'}";
say "$tag {nqp::getattr_i(nqp::decont($c1), P, '$!b')} {nqp::isconcrete(nqp::getattr(nqp::decont($c1), P, '@!c')) ?? 'array' !! 'none'}";

# `$t = nqp::getattr($o, C, '$!a')` on an object and on an Array's storage.
class Q { has $!a }
sub get-object(int $n) {
    my int $i = 0;
    my $t;
    my $o := Q.new;
    nqp::bindattr($o, Q, '$!a', 'q');
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::getattr($o, Q, '$!a')),
        ($i = nqp::add_i($i, 1))));
    "$tag $t"
}
$r = get-object(1000) for ^20;
say $r;

sub get-storage(int $n) {
    my int $i = 0;
    my $t;
    my @r = 1, 2, 3;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::getattr(@r, List, '$!reified')),
        ($i = nqp::add_i($i, 1))));
    "$tag {nqp::elems(nqp::decont($t))}"
}
$r = get-storage(1000) for ^20;
say $r;

# A receiver the loop also stores into keeps the generic path.
sub get-moving(int $n) {
    my int $i = 0;
    my $t;
    my $o := Q.new;
    nqp::bindattr($o, Q, '$!a', 'm');
    my $p;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::getattr($o, Q, '$!a')),
        ($p = $o),
        ($i = nqp::add_i($i, 1))));
    "$tag $t"
}
$r = get-moving(1000) for ^20;
say $r;

# The read attribute written through a second name in the same loop: each
# read sees the previous iteration's write, so it is not loop-invariant.
sub get-written(int $n) {
    my int $i = 0;
    my $t;
    my $o := Q.new;
    nqp::bindattr($o, Q, '$!a', 0);
    my $d := $o;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::getattr($o, Q, '$!a')),
        nqp::bindattr($d, Q, '$!a', nqp::add_i($i, 0)),
        ($i = nqp::add_i($i, 1))));
    "$tag $t"
}
$r = get-written(1000) for ^20;
say $r;

# The hash an `atkey` reads replaced later in the same loop: the next
# iteration's read must see the new (empty) hash.
sub atkey-replaced(int $n) {
    my int $i = 0;
    my $t;
    my $h = nqp::hash();
    nqp::bindkey(nqp::decont($h), 'k', 'v');
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($t = nqp::atkey(nqp::decont($h), 'k')),
        ($h = nqp::hash()),
        ($i = nqp::add_i($i, 1))));
    "$tag {nqp::isnull(nqp::decont($t)) ?? 'null' !! $t}"
}
$r = atkey-replaced(1000) for ^20;
say $r;
