# A loop that calls a unit sub runs as a loop kernel on a worker thread too
# (#19919). A `start` block's body runs with no compilation unit's sub table,
# so its calls reach unit subs through bodies compiled on the fly; the loop
# kernel's callee lookup used to accept only the unit table's bodies, so on a
# worker every iteration went through the generic call (~60x slower than the
# same loop on the main thread).
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-worker-sub-call.raku').Str;
ok $fixture.IO.e, "fixture is where this test expects it ($fixture)";

my %env = %*ENV;
%env<MUTSU_VM_STATS> = '1';
my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
my $out = $proc.out.slurp(:close);
my $err = $proc.err.slurp(:close);

is $proc.exitcode, 0, 'the fixture runs clean' or diag $err;
is $out.lines.join(' '), 'start=20000 thread-block=20000 main=20000',
    'every thread computes the same result';

# Not vacuous: on mutsu, the loop ran as a kernel once per run (three worker
# runs, one of them `&work` itself, and one main-thread run) rather than
# falling back to the generic call per iteration.
if $*VM.name eq 'mutsu' {
    my $stats = $err.lines.first(*.contains('loop-kernel:')) // '';
    ok $stats ~~ / 'entries=' (\d+) / && $0 >= 4,
        "the loop kernel was entered on every thread ($stats)";
}
else {
    skip 'loop-kernel stats are mutsu-only';
}
