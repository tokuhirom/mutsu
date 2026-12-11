# #20991: a TRIR call that hands a container to a read-only parameter binds
# the container's VALUE, through every door.
#
# `nqp::atpos` on a List's `$!reified` view hands out the element's Scalar.
# The first call of a `CallGen` site goes through the general binder, which
# binds a read-only parameter to the value; a later call takes the site's
# TRIR link, which bound the Scalar itself. The callee's `text.NFD` then met
# a container and died "No such method 'NFD' for invocant of type 'Str'" --
# on the second element, never the first, which is what made JSON::Fast's
# rewritten encoder fail only for some hash orders. An inlined callee's `$`
# parameter slot takes the Scalar as computed, so its value-only method call
# has to read through it, as the VM's `CallMethod` does.
#
# rakudo cannot run the fixture (its Array keeps no `$!reified` a routine can
# read this way), so the oracle is the untyped path, as in the issue.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-linked-call-container-arg.raku').Str;

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

# The fixture runs its calls twice.
is $on-out, q:to/END/ x 2, 'every element is written, the first and the later ones';
    items => A \"q\",B,3,C,
    total-nfd => 7
    END

# Not vacuous: the calls after the first took their sites' TRIR links.
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok %n<completed> == 4 && %n<bails> == 0 && %n<gen-links> > 0 && %n<inlined> > 0,
    'the routines ran in TRIR, through linked call sites and inlined callees'
    or diag "trir stats line was: '$stats'";
