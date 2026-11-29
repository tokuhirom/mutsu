# ADR-0110 §3.1: a TRIR routine re-reads its free variables after every call.
#
# `probe` reads the free variable `$table` before and after a call. The call
# either leaves `$table` alone, mutates the list in place, rebinds it, or
# assigns a fresh list to it. The reseed after the call keeps a slot that
# still holds its binding's word and reloads one whose binding moved, so every
# variant must see what the callee left behind. The answers are rakudo's.
use Test;
use nqp;

plan 7;

my $table := nqp::list_i(10, 20, 30);
my $other := nqp::list_i(7, 8, 9);
my $plain = nqp::list_i(1, 2, 3);

my sub swap-table(int $x) { $table := $other; $x }
my sub poke-table(int $x) { nqp::bindpos_i($table, 0, 99); $x }
my sub keep(int $x) { $x }
my sub assign-plain(int $x) { $plain = nqp::list_i(5, 6); $x }

my sub probe(int $mode) {
    my int $a = nqp::atpos_i($table, 0);
    nqp::if(nqp::iseq_i($mode, 1), swap-table(0),
      nqp::if(nqp::iseq_i($mode, 2), poke-table(0), keep(0)));
    nqp::add_i(nqp::mul_i($a, 1000), nqp::atpos_i($table, 0))
}

my sub probe-plain(int $mode) {
    my int $a = nqp::atpos_i(nqp::decont($plain), 0);
    nqp::if(nqp::iseq_i($mode, 1), assign-plain(0), keep(0));
    nqp::add_i(nqp::mul_i($a, 1000), nqp::atpos_i(nqp::decont($plain), 0))
}

is probe(0), 10010, 'a call that writes nothing leaves the free variable as it was';
is probe(0), 10010, 'and does so again on the next call';
is probe(2), 10099, 'an in-place write through the free variable is seen after the call';
is probe(1), 99007, 'a rebind of the free variable is seen after the call';
is probe(0), 7007, 'the next call starts from the rebound value';
is probe-plain(0), 1001, 'an assigned free variable reads unchanged across a call';
is probe-plain(1), 1005, 'an assignment to it inside the call is seen after the call';
