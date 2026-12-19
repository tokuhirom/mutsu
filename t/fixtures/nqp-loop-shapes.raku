# nqp-shaped loops (ADR-9291 D1/D2). Run by t/vm/nqp-loop-shapes.t with the
# lowering on, with MUTSU_NQP_TYPED_OPS=off and MUTSU_NQP_WHILE_LOOP=off, and
# with MUTSU_KERNEL=off: every line must come out the same.
use nqp;

my $w = 'outer';   # an outer read keeps the subs off TRIR, like module code

sub count-while(int $n) {
    my int $i = 0;
    my int $s = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(($s = nqp::add_i($s, $i)), ($i = nqp::add_i($i, 1))));
    "$w $i $s"
}
say count-while(1000);
say count-while(0);

sub count-until(int $n) {
    my int $i = 0;
    nqp::until(nqp::isge_i($i, $n), ($i = nqp::add_i($i, 3)));
    "$w $i"
}
say count-until(1000);

# The three-operand form: the post step runs after every body.
sub with-post(int $n) {
    my int $i = 0;
    my int $odd = 0;
    nqp::while(nqp::isle_i($i, $n), nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), ($odd = nqp::add_i($odd, 1))), ($i = nqp::add_i($i, 1)));
    "$w $i $odd"
}
say with-post(999);

# Every comparison, in a loop long enough to enter a kernel.
sub comparisons(int $n) {
    my int $i = 0;
    my int $lt = 0; my int $le = 0; my int $gt = 0; my int $ge = 0; my int $eq = 0; my int $ne = 0;
    my int $mid = 500;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::if(nqp::islt_i($i, $mid), ($lt = nqp::add_i($lt, 1))),
        nqp::if(nqp::isle_i($i, $mid), ($le = nqp::add_i($le, 1))),
        nqp::if(nqp::isgt_i($i, $mid), ($gt = nqp::add_i($gt, 1))),
        nqp::if(nqp::isge_i($i, $mid), ($ge = nqp::add_i($ge, 1))),
        nqp::if(nqp::iseq_i($i, $mid), ($eq = nqp::add_i($eq, 1))),
        nqp::unless(nqp::isne_i($i, $mid), ($ne = nqp::add_i($ne, 1))),
        ($i = nqp::add_i($i, 1))));
    "$w $lt $le $gt $ge $eq $ne"
}
say comparisons(1000);

# Wrapping arithmetic at the 64-bit edge.
sub wraps() {
    my int $max = 9223372036854775807;
    my int $min = -9223372036854775808;
    my int $one = 1;
    my int $two = 2;
    (nqp::add_i($max, $one), nqp::sub_i($min, $one), nqp::mul_i($max, $two)).join(' ')
}
say wraps();

sub bits() {
    my int $a = -6;
    my int $b = 0x7FFF_FFFF;
    my int $c = 12;
    (nqp::bitand_i($a, $b), nqp::bitor_i($a, $c), nqp::bitxor_i($a, $c), nqp::bitand_i($c, 5)).join(' ')
}
say bits();

# A comparison in value position stays an int 0/1, not a Bool.
sub as-value() {
    my int $a = 3;
    my int $b = 4;
    my $r = nqp::islt_i($a, $b);
    my $s = nqp::iseq_i($a, $b);
    "{$r.^name} $r {$s.^name} $s"
}
say as-value();

# A `my` inside the loop belongs to the enclosing scope: still visible after.
sub decl-in-body(int $n) {
    my int $i = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts((my $last := $i), ($i = nqp::add_i($i, 1))));
    "$w $last"
}
say decl-in-body(5);

# Untyped operands keep the generic op.
sub untyped($n) {
    my $i = 0;
    nqp::while(nqp::islt_i($i, $n), ($i = nqp::add_i($i, 1)));
    "$w $i"
}
say untyped(300);

# The loop is sunk inside nqp::stmts, and `return` leaves from inside it.
sub returns-from-loop(int $n) {
    my int $i = 0;
    nqp::stmts(nqp::while(nqp::islt_i($i, $n), nqp::if(nqp::iseq_i($i, 700), (return "$w returned $i"), ($i = nqp::add_i($i, 1)))));
    "$w fell through $i"
}
say returns-from-loop(1000);
say returns-from-loop(10);
