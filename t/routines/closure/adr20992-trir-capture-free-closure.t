# ADR-20992 B.6: a routine whose only inner code is a capture-free
# WhateverCode literal (`*.key`) runs in TRIR instead of declining. The
# literal is built by the VM's own closure builder from the template the
# routine's bytecode compile produced, so each call makes a fresh
# WhateverCode that outlives the routine. Also pinned: the zen slice
# (`$x<>`) and `=:=` between two bare values, which the same JSON::Fast
# helper (`pretty-associative`) needs.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# routines are accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-capture-free-closure.raku').Str;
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
    assoc => a=1,a=1,b=2,c=3,y=7,x=9,
    keyer => q WhateverCode False
    same => True False False
    assoc => a=1,a=1,b=2,c=3,y=7,x=9,
    keyer => q WhateverCode False
    same => True False False
    END

my @routines = <assoc make-keyer is-true>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @routines.sort.List && %n<completed> >= 10 && %n<bails> == 0,
    'the routines are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
