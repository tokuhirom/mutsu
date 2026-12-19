# ADR-9291 D7: a loop kernel takes `$t := $u` and `$t := <constant>` and
# runs each such bind once per run, at its place in the first iteration
# that reaches it. Every shape must print what the interpreter prints: the
# names share a container after the loop, a constant bind leaves the target
# immutable, a loop with no iteration binds nothing, two binds of one target
# keep the loop off the kernel, a bail after the bind reruns it on the
# generic path, and a closure made before the loop sees the rebound target.
#
# The shapes live in t/fixtures/nqp-kernel-scalar-bind.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-scalar-bind.raku').Str;
ok $fixture.IO.e, "fixture is where this test expects it ($fixture)";

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off-code, $off-out) = transcript({ MUTSU_KERNEL => 'off' });

is $on-code + $off-code, 0, 'the fixture runs clean with kernels on and off' or diag $on-err;
is $on-out, $off-out, 'loop kernels agree with the interpreter';

is $on-out.lines.join("\n"), q:to/END/.chomp, 'the expected answers (rakudo\'s)';
    outer 9 3
    outer y
    outer 5 died
    outer abc
    outer True
    outer False
    outer 2
    outer 5 9223372036854776000
    outer 12
    END

# Not vacuous: the bind loops ran in kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $bails = $line ~~ / 'bails=' (\d+) / ?? +$0 !! 0;
ok $entries >= 7 && $bails >= 1, "the bind loops ran in kernels ($line)";
