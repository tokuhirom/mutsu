# ADR-20992: a frame-lexical routine (ADR-0113, a `my sub` its declaring
# routine only ever calls by bare name) runs its TRIR chunk. JSON::Fast's
# `to-json` helpers are all such routines, and before this none of them
# was ever entered: the frame-lexical call went straight to the untyped body.
#
# Its free variables are its declaring activation's, seeded from the hidden
# aliases the declaration bound, never from a same-named program-scope
# routine that shares its body (and chunk). A TRIR body's call to a sibling
# reaches the sibling, which no registry holds: linked when the sibling has a
# chunk, untyped when it has none.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# routines are accepted and entered, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-frame-lexical-call.raku').Str;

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
    render => a,b,<,>,!, | x;y;z;<;>;!;
    sv => main-s one/one two/two main-s
    nest => in2,out2[in1,out1[in0,out0[-]]]
    maker => a1 b2 a1c1
    render => a,b,<,>,!, | x;y;z;<;>;!;
    sv => main-s one/one two/two main-s
    nest => in2,out2[in1,out1[in0,out0[-]]]
    maker => a1 b2 a1c1
    END

my @routines = <keep out-one out-all sv add log-it>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
# 58 entries from bytecode (every frame-lexical call but `out-one`'s) and 10
# linked calls from `out-all`'s body to `out-one`.
ok @accepted.sort.List eqv @routines.sort.List
    && %n<completed> >= 58 && %n<gen-links> >= 10 && %n<bails> == 0,
    'the frame-lexical routines are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
