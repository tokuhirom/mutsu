# Shapes for t/vm/nqp-kernel-create-virtual.t (ADR-9291 K3): `$x :=
# nqp::create(C)` in a loop body, reached only through nqp attribute ops,
# kept as lanes; the variable must hold the last iteration's object after the
# loop. Each sub reads the outer `$w` so that it runs on the VM (where loop
# kernels run). A bound value is `nqp::add_i($i, 0)`, not `$i`: rakudo binds
# a native lexical itself, which mutsu does not.
use nqp;

my $w = 'outer';

class Cell { has $.value; has int $.count; has num $.weight }

# The benchmark's shape: create, bind an object attribute and a native one,
# test the type, read the native one back.
sub objects(int $n) {
    my int $i = 0;
    my int $sum = 0;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        nqp::bindattr($cell, Cell, '$!value', nqp::add_i($i, 0)),
        nqp::bindattr_i($cell, Cell, '$!count', 2),
        nqp::if(nqp::istype($cell, Cell),
            ($sum = nqp::add_i($sum, nqp::getattr_i($cell, Cell, '$!count')))),
        ($i = nqp::add_i($i, 1))));
    "$w $sum {$cell.value} {$cell.count} {$cell.^name}"
}
say objects(1000);

# A `num` lane read back, and an attribute the loop never binds (it keeps
# what `nqp::create` gave it).
sub weights(int $n) {
    my int $i = 0;
    my $total = 0e0;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        nqp::bindattr_n($cell, Cell, '$!weight', 0.5e0),
        ($total = $total + nqp::getattr_n($cell, Cell, '$!weight')),
        ($i = nqp::add_i($i, 1))));
    "$w $total {$cell.weight} {$cell.count} {$cell.value.raku}"
}
say weights(1000);

# A bail after the create (the `+` overflows): the variable must still hold
# the last completed iteration's object when the generic rerun ends the loop.
sub bail-late(int $n) {
    my int $i = 0;
    my $s = 9223372036854775000;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        nqp::bindattr_i($cell, Cell, '$!count', nqp::add_i($i, 0)),
        ($s = $s + 1),
        ($i = nqp::add_i($i, 1))));
    "$w {$cell.count} $s"
}
say bail-late(1000);

# A read before the bind in the same iteration: the region must not take it
# (the read sees what `nqp::create` gave, not the last bind).
sub read-first(int $n) {
    my int $i = 0;
    my int $sum = 0;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        ($sum = nqp::add_i($sum, nqp::getattr_i($cell, Cell, '$!count'))),
        nqp::bindattr_i($cell, Cell, '$!count', 7),
        ($i = nqp::add_i($i, 1))));
    "$w $sum {$cell.count}"
}
say read-first(1000);

# The object escapes into an array: the region must not take it.
sub escapes(int $n) {
    my int $i = 0;
    my @keep;
    my $cell;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($cell := nqp::create(Cell)),
        nqp::bindattr_i($cell, Cell, '$!count', nqp::add_i($i, 0)),
        @keep.push($cell),
        ($i = nqp::add_i($i, 1))));
    "$w {@keep.elems} {@keep[10].count} {$cell.count}"
}
say escapes(1000);
