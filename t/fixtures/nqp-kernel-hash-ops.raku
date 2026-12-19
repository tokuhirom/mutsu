# Shapes for t/vm/nqp-kernel-hash-ops.t (ADR-9291 K4, Amendment 2):
# constant-key `nqp::bindkey` / `existskey` / `atkey` on an `nqp::hash()`
# storage the loop holds, the writes buffered per iteration and committed at
# its end, a read after the write answered from the buffer. Each sub reads
# the outer `$w` so that it runs on the VM (where loop kernels run), not as a
# TRIR routine.
use nqp;

my $w = 'outer';

# The bench shape: the key chosen between two constants, then a read of one
# of them after the write.
sub odd-even(int $n) {
    my int $i = 0;
    my $h := nqp::hash();
    my int $hits = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindkey($h, nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), 'odd', 'even'), nqp::add_i($i, 0)),
        nqp::if(nqp::existskey($h, 'odd'), ($hits = nqp::add_i($hits, 1))),
        ($i = nqp::add_i($i, 1))));
    "$w $hits {nqp::atkey($h, 'even')} {nqp::atkey($h, 'odd')}"
}
# An `nqp::while` loop enters its kernel once its site is warm (16 entries).
odd-even(1000) for ^20;
say odd-even(1000);

# A write, then an `atkey` of the same key and of another one.
sub read-back(int $n) {
    my int $i = 0;
    my int $t = 0;
    my $h := nqp::hash('other', 7);
    while $i < $n {
        nqp::bindkey($h, 'k', nqp::add_i($i, 0));
        $t = $t + nqp::atkey($h, 'k') + nqp::atkey($h, 'other');
        $i = $i + 1;
    }
    "$w $t {nqp::elems($h)}"
}
say read-back(1000);

# A counter: the read comes before the write.
sub counter(int $n) {
    my int $i = 0;
    my $h := nqp::hash('c', 0);
    while $i < $n {
        nqp::bindkey($h, 'c', nqp::add_i(nqp::atkey($h, 'c'), 3));
        $i = $i + 1;
    }
    "$w {nqp::atkey($h, 'c')}"
}
say counter(1000);

# A read before a conditional write: the first iteration writes.
sub first-seen(int $n) {
    my int $i = 0;
    my $h := nqp::hash();
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::unless(nqp::existskey($h, 'seen'), nqp::bindkey($h, 'seen', nqp::add_i($i, 5))),
        ($i = nqp::add_i($i, 1))));
    "$w {nqp::atkey($h, 'seen')}"
}
first-seen(1000) for ^20;
say first-seen(1000);

# A bail after the write in the same iteration (the `+` overflows): the rerun
# must not apply the write twice.
sub bail-after(int $n) {
    my int $i = 0;
    my $s = 9223372036854775000;
    my $h := nqp::hash('c', 0);
    while $i < $n {
        nqp::bindkey($h, 'c', nqp::add_i(nqp::atkey($h, 'c'), 1));
        $s = $s + 1;
        $i = $i + 1;
    }
    "$w {nqp::atkey($h, 'c')} $s"
}
say bail-after(1000);

# The hash under a second name, read through it after the write: the region
# must not take it (the read would miss the buffered value).
sub alias(int $n) {
    my int $i = 0;
    my int $t = 0;
    my $h := nqp::hash();
    my $g := $h;
    while $i < $n {
        nqp::bindkey($h, 'k', nqp::add_i($i, 0));
        $t = $t + nqp::atkey($g, 'k');
        $i = $i + 1;
    }
    "$w $t"
}
say alias(1000);

# A `Num` value.
sub nums(int $n) {
    my int $i = 0;
    my $f = 0e0;
    my $h := nqp::hash();
    while $i < $n {
        $f = $f + 0.5e0;
        nqp::bindkey($h, 'f', $f);
        $i = $i + 1;
    }
    "$w {nqp::atkey($h, 'f')}"
}
say nums(1000);
