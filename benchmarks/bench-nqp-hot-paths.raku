# nqp-shaped module code (ADR-9291, #9291): the loops lizmat-style and
# `::Fast` modules write by hand. `nqp::while` / `nqp::if` over native-int
# `nqp::` ops, `:=` rebinds of a variable declared before the loop, and the
# object-model ops (`nqp::create`, `bindattr`, `getattr`, `istype`, `hash`,
# `bindkey`, `atkey`). Each routine also reads an outer `my`, as module code
# reads its package's lexicals, so none of it is a closed TRIR routine.
#
# One file for the whole shape rather than one per op: the ADR tracks the
# rows together, and a module loop mixes them the same way.
use nqp;

my $tag = 'nqp';

class Cell { has $.value; has int $.count }

# A counting loop with a branch: native ints and nqp control only.
sub count-odd(int $n) {
    my int $i = 0;
    my int $odd = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), ($odd = nqp::add_i($odd, 1))),
        ($i = nqp::add_i($i, 1))));
    $odd
}

# Rebinding a variable declared before the loop.
sub rebind(int $n) {
    my int $i = 0;
    my $last;
    my @values = 1, 2, 3;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($last := @values),
        ($i = nqp::add_i($i, 1))));
    $last.elems
}

# Build objects and read them back through the object-model ops.
sub objects(int $n) {
    my int $i = 0;
    my int $sum = 0;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        nqp::bindattr($cell, Cell, '$!value', $i),
        nqp::bindattr_i($cell, Cell, '$!count', 2),
        nqp::if(nqp::istype($cell, Cell),
            ($sum = nqp::add_i($sum, nqp::getattr_i($cell, Cell, '$!count')))),
        ($i = nqp::add_i($i, 1))));
    $sum
}

# A native hash written and read by key.
sub hashes(int $n) {
    my int $i = 0;
    my $h := nqp::hash();
    my int $hits = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::bindkey($h, nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), 'odd', 'even'), nqp::add_i($i, 0)),
        nqp::if(nqp::existskey($h, 'odd'), ($hits = nqp::add_i($hits, 1))),
        ($i = nqp::add_i($i, 1))));
    "{$hits} {nqp::atkey($h, 'even')}"
}

sub workload() {
    "$tag {count-odd(400000)} {rebind(20000)} {objects(20000)} {hashes(20000)}"
}

# Warm timed section (convention: benchmarks/bench-regex-match.raku, docs/benchmarks.md):
# two untimed runs, then the timed third, printed as `bench-section-seconds:`, so
# scripts/bench-ci.sh records a `@section` series free of startup.
my $warm = %*ENV<BENCH_DET> ?? 0 !! 2;
workload() for ^$warm;
my $t0 = now;
my $result = workload();
say "bench-section-seconds: {now - $t0}";
say $result;
