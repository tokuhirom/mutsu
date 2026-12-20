# A routine whose `nqp::` loop runs `nqp::create(C)` of a bareword class is
# left to the bytecode path, where a loop kernel takes the loop (ADR-9291 K3,
# K7), instead of TRIR, which runs the create at about 1,000 instructions an
# iteration. The subs read no outer variable, so TRIR would take them
# otherwise. Each shape must print what the interpreter prints.
#
# The shapes live in t/fixtures/nqp-kernel-create-trir.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-create-trir.raku').Str;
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
    P 1000
    999
    before
    END

# Not vacuous: both creating loops ran in kernels.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
ok $entries >= 2, "the creating loops ran in kernels ($line)";
