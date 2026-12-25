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

