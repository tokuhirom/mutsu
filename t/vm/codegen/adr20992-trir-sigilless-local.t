# ADR-20992: a TRIR routine binds a sigilless local (`my \x := EXPR`) --
# JSON::Fast's `my \pairs := associative.list` -- and reads it as a `for`
# source, a method receiver and a call argument. The slot holds exactly the
# bound value, so an itemized value bound from a Pair is iterated once.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# routines are accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-sigilless-local.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_TRIR_DUMP => '1', MUTSU_VM_STATS => '1' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

is $on-out, q:to/END/, 'the transcript carries the expected answers';
    keys => a,b,c,11
    pass => S5
    once => 3 1
    keys => a,b,c,11
    pass => S5
    once => 3 1
    END

my @topical = <keys-of tag pass-on once>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @topical).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @topical.sort.List && %n<completed> >= 6 && %n<bails> == 0,
    'the routines are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
