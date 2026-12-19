# ADR-9291 K2: a loop kernel buffers `nqp::bindattr_i` / `nqp::bindattr_n` on
# an object it holds and commits the writes at the end of each iteration,
# after the iteration's last bail point. Every shape must print what the
# interpreter prints: a bail after a write reruns the iteration once, and a
# read after a write (through the same or another name) keeps the loop off
# the kernel.
#
# The shapes live in t/fixtures/nqp-kernel-attr-writes.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-attr-writes.raku').Str;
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
    outer 2000
    outer 999 500
    outer 334
    outer 1000 9223372036854776000
    outer 499500
    outer 499500
    outer 3000 5000
    outer 999 501
    outer 1000
    outer x
    outer 999 999.5
    outer 499 9223372036854776000
    END

# Not vacuous: the writing loops ran in kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $bails = $line ~~ / 'bails=' (\d+) / ?? +$0 !! 0;
ok $entries >= 5 && $bails >= 1, "the attribute-write loops ran in kernels ($line)";
