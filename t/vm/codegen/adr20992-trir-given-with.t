# ADR-20992 B.1: a TRIR routine runs `with EXPR { ... } else { ... }`,
# `given EXPR { ... }` and the statement-modifier `STMT given EXPR` -- the
# shapes of JSON::Fast's `jsonify` -- instead of declining the routine. The
# topic is a read-only value slot for the block; the `with` probe is the VM's
# `CallDefined` (a user `.defined` is dispatched, a Failure marked handled);
# a modifier's topic is gone after its statement, and a block's `my` is its
# own.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# routines are accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-given-with.raku').Str;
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
    render => 1,"a",null,T,1.5r,2.0r,M3,null,null,|1
    scoped => 7:1 i xy:2 s 10:2 i
    error => no Num
    failure => null,|0 handled=True
    probes => 2
    render => 1,"a",null,T,1.5r,2.0r,M3,null,null,|3
    scoped => 7:1 i xy:2 s 10:2 i
    error => no Num
    failure => null,|0 handled=True
    probes => 4
    END

my @topical = <classify walk scoped>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @topical).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @topical.sort.List && %n<completed> >= 20 && %n<bails> == 0,
    'the topicalizing routines are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
