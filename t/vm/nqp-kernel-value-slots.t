# ADR-9291 D9: a scalar the loop only stores an object-valued nqp result
# into (`$t = nqp::hash()`, `$t = nqp::atkey($h, 'k')`, and since K7
# `$t = nqp::create(C)` and `$t = nqp::getattr($o, C, '$!a')`) keeps that value in
# a lane of the loop kernel and is stored once at the exit or a bail. Every
# shape must print what the interpreter prints: the slot after the loop, a
# loop with no iteration, a bail after the store, `last` and an exception
# out of the body (a LEAVE reading the slot), and a closure, an alias or
# `.VAR` of the slot; for K7 a fresh object per run, a getattr of an
# object and of an Array's storage, and a receiver the loop stores into.
#
# The shapes live in t/fixtures/nqp-kernel-value-slots.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-value-slots.raku').Str;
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
    outer 0
    outer different
    outer v
    outer absent
    outer replaced
    outer kept
    outer 42 9223372036854776000
    outer 7 500
    outer x x 300
    outer c
    outer d
    outer Scalar e
    outer P different
    outer 0 array
    outer q
    outer 3
    outer m
    outer 998
    outer null
    END

# Not vacuous: the value-slot loops ran in kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $bails = $line ~~ / 'bails=' (\d+) / ?? +$0 !! 0;
ok $entries >= 5 && $bails >= 1, "the value-slot loops ran in kernels ($line)";
