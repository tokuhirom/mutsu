# TRIR's typed form of `nqp::create` (#8673): the type comes straight off the
# boxed bank instead of through the generic `nqp::` dispatch, and the body is
# the one the `nqp::` table runs (`Interpreter::nqp_create`).
#
# The fixture creates a codepoint store of every normalization form and fills
# it, an IterationBuffer bound into an Array and pushed onto, two user classes
# (a bare allocation: no attribute defaults, no TWEAK), and two creates of one
# type that must be distinct objects.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# and the routines that create are accepted and carry the typed op.

use Test;

plan 6;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-create-op.raku').Str;

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_TRIR_DUMP => 'ops' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

# The fixture runs its calls twice.
is $on-out, q:to/END/ x 2, 'the transcript carries the expected answers';
    forms => Uni:2:hé NFD:2:hé NFC:2:hé NFKD:2:hé NFKC:2:hé
    array => 0,10,20,30/4
    user => Point undef Built undef
    distinct => 10
    END

my @routines = <mk-uni mk-nfd mk-nfc mk-nfkd mk-nfkc fill-array mk-point mk-built distinct>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every creating routine is accepted into TRIR'
    or diag $on-err;

my $creates = +$on-err.lines.grep(*.contains('CreateO'));
is $creates, 10, 'every nqp::create takes the typed form'
    or diag $on-err;
