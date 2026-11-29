# ADR-19656: a TRIR routine's call to a `my sub` declared later in the same
# scope is linked for good once the scope's exit has proved which routine the
# name denotes.
#
# The answers must match the untyped path and rakudo (the transcript below is
# rakudo's), including the shapes where the proof must NOT hold: a same-named
# sub in a nested block, a `multi`, a wrapper installed after the link, and a
# type-checked parameter refusing a value. And the forward link must actually
# serve calls, or the agreement would be vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-forward-my-sub.raku').Str;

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

is $on-out, q:to/END/, 'the transcript carries the expected answers';
    depth => 3 pos=8
    depth => 1 pos=2
    depth => 4 pos=9
    depth => 3 pos=8
    inner pick-one => 2000
    shadow => 2,3,4
    bump-twice => 12 p=12
    bump-twice => 12 p=12
    bump-twice => 12 p=12
    count-codes => 3,2
    count-codes Str => died: X::TypeCheck::Binding::Parameter
    count-codes again => 3
    before wrap => 2,3,4
    after wrap => 200,300
    multi => Int 1,Str a,Int 2
    END

my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok (%n<forward-links> // 0) > 0 && %n<bails> == 0,
    'forward calls ran through their forward link, with no bail'
    or diag "trir stats line was: '$stats'";
