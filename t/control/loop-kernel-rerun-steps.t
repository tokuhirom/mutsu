# #23932: an iteration that leaves its loop kernel runs again from its start, so
# what it pushed and counted must be taken back first. The shapes live in
# t/fixtures/kernel-rerun-steps.raku; each is run three ways.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-rerun-steps.raku').Str;

sub transcript(%extra-env = {}) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close), $proc.exitcode)
}

my ($on, $err, $code) = transcript();
is $code, 0, 'the fixture runs clean with kernels on' or diag $err;
is $on, transcript({ MUTSU_KERNEL => 'off' })[0], 'kernels on and off agree on every shape';
is $on, transcript({ MUTSU_JIT => 'off' })[0], 'kernels and the interpreter agree on every shape';

my %got = $on.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is %got<push>, (^200).join(' '), 'each value is pushed once';
is %got<nested-long>, '18000,53991000', 'an inner loop longer than the log is not repeated';
is %got<count-new>, '200,200,1', 'each new key is counted once';
is %got<count-again>, '0=40 1=40 2=40 3=40 4=40', 'each present key is counted once';
is %got<words>, 'a=50 b=50 c=50 d=50', 'each key from a list is counted once';
is %got<up-and-down>, '200,0', 'a key stepped up and down stays';

done-testing;
