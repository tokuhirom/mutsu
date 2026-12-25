# ADR-18034 D3 to D5 (#18034): a loop with a branch its kernel cannot run leaves
# the kernel there, runs that iteration on the general path and goes back. The
# shapes live in t/fixtures/kernel-rare-branches.raku; each is run three ways.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-rare-branches.raku').Str;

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

my %got = $on.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });

is %got<for>, '4498500,i699,i1399,i2099,i2799', 'the branch runs once each time it is taken';
is %got<stores>, '2000,2000,1999000,2000,300,300,600,600,900,900,1200,1200,1500,1500,1800,1800',
    'the branch sees the pushes and counts before it, made once';
is %got<rarer-in-branch>, '4498509,k2,k2,k2', 'a loop inside the branch runs once';
is %got<die>, '2501,at 2500', 'an exception in the branch leaves the loop where it is thrown';
is %got<uniprop>, '255,451,65-90,1329-1366', 'the runs of a Unicode property are found';

# How often a loop leaves its kernel: `least` and `most` bails.
sub bails($code) {
    my $line = transcript(['-e', $code], { MUTSU_VM_STATS => '1' })[1].lines.first(*.contains('loop-kernel:')) // '';
    $line ~~ / 'bails=' (\d+) / ?? +$0 !! -1
}
my @cases =
    (4, 4, 'for ^30_000 -> $i { $s += $i; if $i % 7000 == 6999 { @r.push("i$i") } }'),
    (4, 4, 'my $i = 0; while $i < 30_000 { $i++; if $i % 7000 == 6999 { @r.push("i$i") } }'),
    (4, 4, 'loop (my $i = 0; $i < 30_000; $i++) { if $i % 7000 == 6999 { @r.push("i$i") } }'),
    (4, 4, 'for ^30_000 -> $i { $s += $i; r($i) if $i % 7000 == 6999 }'),
    # Taken every other time: the waits between two tries double.
    (1, 20, 'for ^30_000 -> $i { $s += $i; if $i % 2 == 1 { @r.push("i$i") } }'),
    (1, 20, 'my $i = 0; while $i < 30_000 { $i++; if $i % 2 == 1 { @r.push("i$i") } }'),
    # A loop of three iterations started over and over: the wait is kept.
    (1, 20, 'for (^3000).map({ $_ }) -> $r { for ^3 -> $i { if $i == 1 { @r.push("i$i") } } }');
for @cases -> ($least, $most, $loop) {
    my $n = bails('sub r($x) { "r$x" }; my $s = 0; my @r; ' ~ $loop);
    ok $least <= $n <= $most, "$least to $most bails: $loop" or diag "bails=$n";
}

done-testing;
