# ADR-20992 / #20992: after every call out, a TRIR routine asks each cell
# whose value it has loaded whether the cell still holds that value, and the
# answer comes from the cell's `bound` word without its mutex
# (`value::cell_bound`). The callees in the fixture rebind a string, an
# integer and an array the TRIR caller has already read -- through program-
# scope cells and through a routine's own lexicals read by its nested
# routines -- so a stale answer would print the old value.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# readers are accepted into TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-outer-rebind-after-call.raku').Str;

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

is $on-out, q:to/END/, 'every rebind made by a callee is seen after the call';
    a:1|ab:2;2;ab:2|abb:3;3;abb:3|abbb:4;4;1,7,5,
    r,r,
    r,r,
    END

my @routines = <mainline-reader walk>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @routines.sort.List && %n<entries> >= 3 && %n<bails> == 0,
    'the readers are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
