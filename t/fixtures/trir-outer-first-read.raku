# Fixture for t/vm/codegen/adr0110-trir-outer-first-read.t: TRIR routines
# whose free variables are read late, rarely or never in a call.
use nqp;

# JSON::Fast's `str-escape` shape: a package-block `:=` table read only on
# the branch a quote takes.
module Esc {
    my $qq := nqp::list_i(92, 34);

    our sub esc(\text) {
        my $codes := text.NFD;
        my int $i = -1;
        nqp::while(
          nqp::islt_i(++$i, nqp::elems($codes)),
          nqp::if(
            nqp::iseq_i(nqp::atpos_i($codes, $i), 34),
            nqp::splice($codes, $qq, $i++, 1)));
        nqp::strfromcodes($codes)
    }

    our sub rebind-qq() { $qq := nqp::list_i(39, 39) }
}

my @plain = (^20).map: { Esc::esc("plain$_") };
say "plain=", @plain[0], ",", @plain[19];
say "quote=", Esc::esc('a"b');
Esc::rebind-qq();
say "rebound=", Esc::esc('"x"');
say "plain-again=", Esc::esc('y');

# A free variable read for the first time after a call that rebinds it.
my $tab := nqp::list_i(1, 2);
sub rebind-tab(int $x) { $tab := nqp::list_i(5, 6); $x }
sub late(int $m) {
    nqp::if($m, rebind-tab(0), 0);
    nqp::atpos_i($tab, 0)
}
say "late=", late(0), ",", late(1), ",", late(0);

# Read before the call, and again after it.
my $pair := nqp::list_i(3, 4);
sub swap-pair(int $x) { $pair := nqp::list_i(8, 9); $x }
sub both(int $m) {
    my int $a = nqp::atpos_i($pair, 0);
    nqp::if($m, swap-pair(0), 0);
    nqp::add_i(nqp::mul_i($a, 10), nqp::atpos_i($pair, 0))
}
say "both=", both(0), ",", both(1), ",", both(0);

# An inlined callee whose free variable sits on a rare branch.
my $hit := nqp::list_i(7, 70);
sub pick(int $c) { nqp::iseq_i($c, 34) ?? nqp::atpos_i($hit, 1) !! $c }
sub use-pick(int $c) { nqp::add_i(pick($c), 1) }
say "pick=", (65, 34, 66, 34).map({ use-pick($_) }).join(",");
$hit := nqp::list_i(0, 700);
say "pick-rebound=", use-pick(34), ",", use-pick(1);

# A free variable never read in most calls, rebound from the mainline
# between calls.
my $never := nqp::list_i(11);
sub maybe(int $m) { nqp::if($m, nqp::atpos_i($never, 0), -1) }
my @m = (^5).map: { maybe(0) };
$never := nqp::list_i(22);
say "maybe=", @m.join(","), "|", maybe(1);

# A call that rebinds a package lexical and then re-enters the same routine,
# which re-resolves the bindings; the outer call's first read after it must
# see the new binding, not the one its own seed found.
module Rec {
    my $t := nqp::list_i(1);
    our sub rebind-t() { $t := nqp::list_i(2) }
    our sub f(int $m) {
        nqp::if($m, nqp::stmts(rebind-t(), f(0)), 0);
        nqp::atpos_i($t, 0)
    }
}
say "recursive=", Rec::f(1), ",", Rec::f(0);
