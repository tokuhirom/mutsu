# ADR-9291 K4 (Amendment 2): a loop kernel takes constant-key
# `nqp::bindkey` / `existskey` / `atkey` on an `nqp::hash()` storage it holds.
# A write is buffered and committed at the end of its iteration, and a read
# after it answers from the buffer on a key match. Every shape must print
# what the interpreter prints: a bail after a write reruns the iteration
# once, and a second name for the hash keeps the loop off the kernel.
#
# The shapes live in t/fixtures/nqp-kernel-hash-ops.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-hash-ops.raku').Str;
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
    outer 999 998 999
    outer 506500 2
    outer 3000
    outer 5
    outer 1000 9223372036854776000
    outer 499500
    outer 500
    END

# Not vacuous: the hash loops ran in kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $bails = $line ~~ / 'bails=' (\d+) / ?? +$0 !! 0;
ok $entries >= 5 && $bails >= 1, "the hash loops ran in kernels ($line)";
