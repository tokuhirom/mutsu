use nqp;

# Integer loops written with nqp:: ops. Each is called often enough, and with
# enough iterations, that it moves from TRIR to a loop kernel part way.
sub count-odd(int $n) {
    my int $i = 0;
    my int $odd = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::if(nqp::iseq_i(nqp::bitand_i($i, 1), 1), ($odd = nqp::add_i($odd, 1))),
        ($i = nqp::add_i($i, 1))));
    $odd
}
sub mix(int $n) {
    my int $i = 0;
    my int $h = 7;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        ($h = nqp::bitxor_i(nqp::add_i(nqp::mul_i($h, 31), $i), 5)),
        ($i = nqp::add_i($i, 1))));
    $h
}
sub branches(int $n) {
    my int $i = 0;
    my int $o = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        nqp::if(nqp::isgt_i($i, 3),
            nqp::if(nqp::isgt_i(nqp::bitand_i($i, 7), 4),
                ($o = nqp::add_i($o, 2)),
                nqp::unless(nqp::iseq_i($i, 9), ($o = nqp::sub_i($o, 1)))),
            ($o = nqp::add_i($o, 100))),
        ($i = nqp::add_i($i, 1))));
    $o
}
sub nested(int $n) {
    my int $i = 0;
    my int $o = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(
        (my int $j = 0),
        nqp::while(nqp::islt_i($j, 3), nqp::stmts(
            ($o = nqp::add_i($o, nqp::mul_i($i, $j))),
            ($j = nqp::add_i($j, 1)))),
        ($i = nqp::add_i($i, 1))));
    $o
}
sub until-zero(int $n is copy) {
    my int $steps = 0;
    nqp::until(nqp::isle_i($n, 0), nqp::stmts(
        ($n = nqp::sub_i($n, 3)),
        ($steps = nqp::add_i($steps, 1))));
    "$steps $n"
}
my $scale = 2;
sub outer-read(int $n) {
    my int $i = 0;
    nqp::while(nqp::islt_i($i, $n), ($i = nqp::add_i($i, 1)));
    $i * $scale
}
sub typed(int $n --> Int:D) {
    my int $i = 0;
    nqp::while(nqp::islt_i($i, $n), ($i = nqp::add_i($i, 1)));
    $i
}
# A caller that is itself compiled to TRIR, passing native values.
sub caller(int $n) { count-odd(nqp::add_i($n, 1)) + typed($n) }

for 1..6 {
    say join ' ', count-odd(5000), mix(5000), branches(5000), nested(2000),
        until-zero(5000), outer-read(5000), typed(5000).^name, caller(4001);
    $scale++;
}
say count-odd(3), ' ', mix(0), ' ', branches(12), ' ', until-zero(-1);
