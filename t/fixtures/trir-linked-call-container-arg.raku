use nqp;

# Fixture for t/vm/codegen/adr20992-trir-linked-call-container-arg.t (#20991).
#
# `nqp::atpos` on a List's `$!reified` view hands out the element's Scalar.
# Passed on to a routine, a read-only parameter binds the element's VALUE.
# The first call of a site goes through the general binder, which does that;
# a later call takes the site's TRIR link, which bound the Scalar itself, so
# `text.NFD` in the callee met a container and died "No such method 'NFD'".

my $qq := nqp::list_i(92, 34);

sub escape(\text) {
    my $codes := text.NFD;
    my int $i = -1;
    nqp::while(
      nqp::islt_i(++$i, nqp::elems($codes)),
      nqp::if(
        nqp::iseq_i(nqp::atpos_i($codes, $i), 34),
        nqp::splice($codes, $qq, $i++, 1)));
    nqp::strfromcodes($codes)
}

# A `$` parameter, handed on to a sigilless one that is read at entry.
sub item($out, $obj --> Nil) {
    nqp::if(
      nqp::istype($obj, Str),
      nqp::push_s($out, escape($obj)),
      nqp::push_s($out, $obj.Str));
}

# Each element is the Scalar `nqp::atpos` hands out.
sub items($out, $positional --> Nil) {
    my int $i = -1;
    my $buf := nqp::getattr($positional, List, '$!reified');
    my int $n = nqp::elems($buf);
    nqp::while(
      nqp::islt_i(++$i, $n),
      nqp::stmts(item($out, nqp::atpos($buf, $i)), nqp::push_s($out, ',')));
}

# A small callee is inlined (ADR-8673 D2): its `$` parameter's slot takes
# the element's Scalar as computed, and its value-only method reads through.
sub nfd-len($obj) { nqp::elems($obj.NFD) }

sub total-nfd($positional) {
    my int $i = -1;
    my int $total = 0;
    my $buf := nqp::getattr($positional, List, '$!reified');
    my int $n = nqp::elems($buf);
    nqp::while(
      nqp::islt_i(++$i, $n),
      ($total = nqp::add_i($total, nfd-len(nqp::atpos($buf, $i)))));
    $total
}

for ^2 {
    my str @out;
    my $out := @out;
    my @src = 'A "q"', 'B', 3, 'C';
    my $src := @src;
    items($out, $src);
    say 'items => ', @out.join;
    my @words = 'ab', 'é', 'xyz';
    my $words := @words;
    say 'total-nfd => ', total-nfd($words);
}
