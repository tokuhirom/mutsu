# ADR-20992: a TRIR frame-lexical routine that calls a sibling by bare name
# hands the sibling its declaring activation, and the sibling's free-variable
# bindings are memoized per activation (`TrFrame::activation`). A second
# activation of the declaring routine, started from inside the first (a
# `.Str` that renders again), must get its own bindings, and the first must
# get its own back when the second returns.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# siblings are accepted and gen-linked, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-frame-lexical-activation.raku').Str;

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

is $on-out, q:to/END/, 'each activation writes its own buffer';
    a|1|;a|2|;a|3|;
    outer|inner1|1|;inner1|2|;|;outer|x|;outer|inner2|1|;inner2|2|;|;
    b|y|;
    END

my @routines = <leaf wrap>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @routines.sort.List && %n<gen-links> >= 10 && %n<bails> == 0,
    'the siblings are accepted into TRIR and gen-linked'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
