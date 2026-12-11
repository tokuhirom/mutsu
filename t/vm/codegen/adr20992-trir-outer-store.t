# ADR-20992 B.3 (writes): a TRIR routine assigns a free scalar of an
# enclosing scope -- JSON::Fast's `$comma = ...` in its `pretty-*` helpers --
# through the variable's shared cell (`StoreOuter`), instead of declining the
# routine. The write checks the cell's own constraint exactly as the untyped
# store does (a nominal type, a `where` subset), goes where the variable is
# bound (another variable's container, a Proxy's STORE), and a later read,
# in the routine or in its caller, sees it.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# writers are accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-outer-store.raku').Str;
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
    render => i|,  |i|,    |d|,  |d|, i|,   |d|,
    typed => 3 Type check failed in assignment to $n; expected Int but got Str ("x")
    refined => 4 Type check failed in assignment to $n; expected <anon> but got Int (-1)
    top => c
    bound => 7 7 10 10
    render => i|,  |i|,    |d|,  |d|, i|,   |d|,
    typed => 3 Type check failed in assignment to $n; expected Int but got Str ("x")
    refined => 4 Type check failed in assignment to $n; expected <anon> but got Int (-1)
    top => c
    bound => 7 7 10 10
    END

my @writers = <indent dedent put-n put-w top-set alias-set proxy-set>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @writers).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @writers.sort.List && %n<completed> >= 20 && %n<bails> == 0,
    'the writers are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
