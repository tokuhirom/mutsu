use nqp;
use Test;

# Native-int comparisons joined by `&&` / `||` in the condition of an `nqp::`
# form (#15786): the operands are evaluated in order, the right one only when
# the left one does not settle the answer.

plan 22;

sub between(int $lo, int $hi, int $v) {
    nqp::if(nqp::isge_i($v, $lo) && nqp::isle_i($v, $hi), 'in', 'out')
}
is (between(2, 5, $_) for ^8), <out out in in in in out out>, 'nqp::if of two comparisons';
sub outside(int $lo, int $hi, int $v) {
    nqp::unless(nqp::islt_i($v, $lo) || nqp::isgt_i($v, $hi), 'in', 'out')
}
is (outside(2, 5, $_) for ^8), <out out in in in in out out>, 'nqp::unless of two comparisons';

sub search(\h, $needle) {
    my int $start;
    my int $end = h.elems - 1;
    my int $i = nqp::div_i(h.elems, 2);
    nqp::while(
      nqp::isge_i($i, $start) && nqp::isle_i($i, $end),
      nqp::if(
        nqp::eqaddr((my $c := $needle cmp h.AT-POS($i)), Order::Less),
        nqp::stmts(($end = nqp::sub_i($i, 1)), ($i = nqp::div_i(nqp::add_i($start, nqp::add_i($end, 1)), 2))),
        nqp::if(
          nqp::eqaddr($c, Order::More),
          nqp::if(
            nqp::islt_i($i, $end),
            nqp::stmts(($start = nqp::add_i($i, 1)), ($i = nqp::div_i(nqp::add_i($start, nqp::add_i($end, 1)), 2))),
            (return -1 - $i)
          ),
          (return nqp::add_i($i, 0))
        )
      )
    );
    'none ' ~ $i
}
my @a = (^40).map(* * 2);
is (search(@a, $_) for @a), (^40), 'a binary search finds every element';
is (search(@a, 79), search(@a, -1), search([], 1)), (-40, 'none 0', 'none 0'), 'and stops where there is none';
is (search(@a, $_ % 40 * 2) for ^400).sum, 7800, 'called often enough to be compiled';
is search(<a c e g>, 'e'), 2, 'over strings';

{
    my int $i = 0;
    my int $n = 0;
    nqp::while(nqp::islt_i($i, 10) && nqp::isne_i($n, 6), nqp::stmts(($n = nqp::add_i($n, 2)), ($i = nqp::add_i($i, 1))));
    is ($i, $n), (3, 6), 'the right operand ends the loop';
    $i = 0; $n = 0;
    nqp::until(nqp::isge_i($i, 10) || nqp::iseq_i($n, 6), nqp::stmts(($n = nqp::add_i($n, 2)), ($i = nqp::add_i($i, 1))));
    is ($i, $n), (3, 6), 'nqp::until with ||';
    $i = 0;
    nqp::while(nqp::islt_i($i, 10) && nqp::islt_i($i, 7) && nqp::islt_i($i, 5), ($i = nqp::add_i($i, 1)));
    is $i, 5, 'three operands';
    $i = 0;
    nqp::while((nqp::islt_i($i, 3) || nqp::iseq_i($i, 3)) && nqp::islt_i($i, 9), ($i = nqp::add_i($i, 1)));
    is $i, 4, 'nested operands';
    $i = 0;
    nqp::repeat_while(nqp::islt_i($i, 3) && nqp::islt_i($i, 9), ($i = nqp::add_i($i, 1)));
    is $i, 3, 'nqp::repeat_while';
}

{
    my @log;
    sub t($n) { @log.push($n); $n }
    my int $one = 1;
    my int $two = 2;
    is nqp::if(nqp::islt_i($two, $one) && t(1), 'y', 'n'), 'n', 'a false left operand';
    is +@log, 0, 'leaves the right one alone';
    is nqp::if(nqp::islt_i($one, $two) || t(1), 'y', 'n'), 'y', 'a true left operand of ||';
    is +@log, 0, 'too';
    is nqp::if(t(0) || nqp::islt_i($one, $two), 'y', 'n'), 'y', 'a call as the left operand';
    is nqp::if(t(3) && nqp::islt_i($two, $one), 'y', 'n'), 'n', 'and with &&';
    is @log, (0, 3), 'each asked once';
    my int $i = 0;
    is nqp::if(nqp::islt_i(($i = nqp::add_i($i, 1)), 5) && nqp::iseq_i($i, 1), $i, 'n'), 1, 'a store in the left operand is seen by the right';
}

{
    my uint $big = 18446744073709551615;
    my uint $u = 1;
    my int $one = 1;
    is nqp::if(nqp::iseq_i($one, 1) && $big > $u, 'y', 'n'), 'y', 'an ordinary comparison beside a typed one';
    my $boxed = 3;
    is nqp::if(nqp::iseq_i($one, 1) && nqp::isgt_i($boxed, 2), 'y', 'n'), 'y', 'a boxed operand';
    is (nqp::iseq_i($one, 1) && nqp::isgt_i($one, 5)), 0, 'outside a condition the value stays an int';
}
