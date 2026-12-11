# ADR-20992 B.3 (reads): a TRIR routine reads a free `@`/`%` variable of an
# enclosing scope -- JSON::Fast's `@out`, which every `to-json` helper pushes
# onto -- through the free-variable machinery a free scalar uses, instead of
# declining the routine. The aggregate is shared, so an `nqp::push_s` onto it
# writes the enclosing scope's own.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# including a caller with same-named aggregates of its own and nested subs
# reaching their own activation's `@out`; the program-scope readers are
# accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-free-aggregate-read.raku').Str;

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
    render => a,b, 10 4 | x;y;z; 10 6
    shadowing => 0 3
    log => one,two,x,y 3
    render => a,b, 10 4 | x;y;z; 10 6
    shadowing => 0 3
    log => one,two,x,y,one,two,x,y 3
    END

my @readers = <log-line depth emit count-seen emit-all>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @readers);
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @readers.sort.List && %n<completed> > 0 && %n<bails> == 0,
    'the readers are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
