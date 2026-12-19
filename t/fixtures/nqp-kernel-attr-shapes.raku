# Shapes for t/vm/nqp-kernel-attr-reads.t (ADR-9291 K1): `nqp::getattr_i` /
# `nqp::getattr_n` on an object a loop only reads. Each sub reads the outer
# `$w` so that it runs on the VM (where loop kernels run), not as a TRIR
# routine.
use nqp;

my $w = 'outer';

class Cell { has int $.count; has num $.weight }
class SubCell is Cell { has int $.extra }

# An object bound with `:=`, as nqp code binds it.
sub bound-read(int $n) {
    my int $i = 0; my int $s = 0;
    my $c := nqp::create(Cell);
    nqp::bindattr_i($c, Cell, '$!count', 3);
    nqp::while(nqp::islt_i($i, $n),
        nqp::stmts(($s = nqp::add_i($s, nqp::getattr_i($c, Cell, '$!count'))), ($i = nqp::add_i($i, 1))));
    "$w $s"
}
say bound-read(1000);

# An object in a plain container, read inside a Raku `while`.
sub container-read(int $n) {
    my int $i = 0; my int $s = 0;
    my $c = Cell.new(count => 7);
    while $i < $n { $s = $s + nqp::getattr_i(nqp::decont($c), Cell, '$!count'); $i = $i + 1 }
    "$w $s"
}
say container-read(1000);

# A `num` attribute.
sub num-read(int $n) {
    my int $i = 0; my $f = 0e0;
    my $c := nqp::create(Cell);
    nqp::bindattr_n($c, Cell, '$!weight', 0.5e0);
    while $i < $n { $f = $f + nqp::getattr_n($c, Cell, '$!weight'); $i = $i + 1 }
    "$w $f"
}
say num-read(1000);

# A subclass instance, read through its parent's attribute.
sub subclass-read(int $n) {
    my int $i = 0; my int $s = 0;
    my $c := SubCell.new(count => 2, extra => 9);
    while $i < $n { $s = $s + nqp::getattr_i($c, Cell, '$!count') + nqp::getattr_i($c, SubCell, '$!extra'); $i = $i + 1 }
    "$w $s"
}
say subclass-read(1000);

# Overflow: the read stays exact up to the bail of the `+`.
sub overflow-read(int $n) {
    my int $i = 0; my $s = 9223372036854775000;
    my $c := Cell.new(count => 1);
    while $i < $n { $s = $s + nqp::getattr_i($c, Cell, '$!count'); $i = $i + 1 }
    "$w $s"
}
say overflow-read(1000);

# `nqp::istype` of a carried object against a class, a parent, a role and an
# unrelated type: the entry's answer for the whole run.
role Tagged { }
class Marked is Cell does Tagged { }
sub istype-read(int $n) {
    my int $i = 0; my int $a = 0; my int $b = 0; my int $r = 0; my int $u = 0;
    my $c := Marked.new(count => 1);
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::if(nqp::istype($c, Marked), ($a = nqp::add_i($a, 1))),
        nqp::if(nqp::istype($c, Cell), ($b = nqp::add_i($b, 1))),
        nqp::if(nqp::istype($c, Tagged), ($r = nqp::add_i($r, 1))),
        nqp::if(nqp::istype($c, Str), ($u = nqp::add_i($u, 1))),
        ($i = nqp::add_i($i, 1))));
    "$w $a $b $r $u"
}
say istype-read(1000);
