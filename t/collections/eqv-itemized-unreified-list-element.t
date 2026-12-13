use v6;
use Test;

# eqv reads an itemized element that is a not-yet-reified `.list` (#21724,
# MCP::Server's t/17-modern-interface.rakutest).

plan 3;

my $l = (2, 4).map(* + 0).list;
ok ($l,) eqv ((2, 4),), 'an itemized lazy .list element compares by its elements';

my @t = ({ notified => (2, 4).map(* + 0).list },);
ok @t.map(*<notified>).List eqv ((2, 4),), 'a hash value read back through *<key>';
is-deeply @t.map(*<notified>).List, ((2, 4),), 'is-deeply agrees';
