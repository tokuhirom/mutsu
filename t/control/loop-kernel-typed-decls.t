# ADR-18034 D1 and D2 (#12151, #18034): a loop with a typed declaration, a typed
# parameter, `next`, `last`, a nested C-style `loop`, `!` or a constant condition
# runs in a loop kernel, and leaves what the generic path leaves. The shapes
# live in t/fixtures/kernel-typed-loops.raku; each is run three ways.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-typed-loops.raku').Str;

sub transcript(@args, %extra-env = {}) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, |@args, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close), $proc.exitcode)
}

my ($on, $err, $code) = transcript([$fixture]);
is $code, 0, 'the fixture runs clean with kernels on' or diag $err;
is $on, transcript([$fixture], { MUTSU_KERNEL => 'off' })[0], 'kernels on and off agree on every shape';
is $on, transcript([$fixture], { MUTSU_JIT => 'off' })[0], 'kernels and the interpreter agree on every shape';

# The answers rakudo gives, for the shapes most easily got wrong.
my %got = $on.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<int-restarts Int-one-branch Int-one-branch-dies Int-next-before Int-in-nested user-Int bad-later cstyle while phasers stores pushes>.List,
    ('0', '12000', 'X::Numeric::Uninitialized,899', '3000000', '3036', 'X::TypeCheck::Assignment,0',
     'X::TypeCheck::Assignment,2499', '2501,2084167', '2501,2084167', '15625,251,10', '31626,15625', '252').List,
    'the transcript carries the expected answers';

# Every spelling of the ADR's first table runs in a kernel.
my @spellings =
    'my Int $m = $i + 1; $s += $m',
    'my int $m = $i + 1; $s += $m',
    'my num $m = 1e0; $s += $i',
    'my int $m; $m = $i; $s += $m',
    'my Int $m; $m = $i; $s += $m',
    'last if $i == -1; $s += $i',
    'next if $i == 5; $s += $i',
    'if $i > 3 && !($i == 7) { $s += $i }',
    'loop (my $j = 0; $j < 2; $j++) { $s += $j }',
    'my $j = 0; loop { $j++; last }; $s += $j';
my @loops = @spellings.map({ 'my $s = 0; for 1..3000 -> $i { ' ~ $_ ~ ' }' });
@loops.append:
    'my $s = 0; for 1..3000 -> int $i { $s += $i }',
    'my $s = 0; for 1..3000 -> Int $i { $s += $i }',
    'my Int $s = 0; for 1..3000 -> $i { $s += $i }',
    'my $i = 0; while $i < 3000 { $i++; last if $i == -1 }',
    'my $s = 0; my $i = 0; while $i < 3000 { my int $m = $i; my Int $k; $k = 2; $s += $m + $k; $i++ }',
    'my $s = 0; loop (my int $i = 0; $i < 3000; $i++) { my Int $m = $i * 2; next if $m == 8; $s += $m }';
for @loops -> $loop {
    my $stats = transcript(['-e', $loop], { MUTSU_VM_STATS => '1' })[1].lines.first(*.contains('loop-kernel:')) // '';
    # One entry that finishes the loop; an inner loop entered on its own would
    # count many.
    ok $stats ~~ / 'entries=1 ' .* 'bails=0' /, "one kernel run: $loop" or diag $stats;
}

# A kernel leaves its loop when another thread exits the program.
for 'loop { }', 'my $i = 0; for ^100_000_000_000 { $i = $_ }', 'my int $i; while True { $i = 5 }' -> $loop {
    is transcript(['-e', 'END { say "end ran" }; start { exit 6 }; ' ~ $loop])[0, 2].join, "end ran\n6",
        "END runs when a thread exits during: $loop";
}

done-testing;
