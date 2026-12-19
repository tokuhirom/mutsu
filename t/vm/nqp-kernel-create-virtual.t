# ADR-9291 K3: a loop kernel keeps `$x := nqp::create(C)` as lanes when the
# loop reaches `$x` only through nqp attribute ops, and builds the last
# iteration's object once when the loop ends (or bails). Every shape must
# print what the interpreter prints (and rakudo), and the loops must have run
# in kernels.
#
# The shapes live in t/fixtures/nqp-kernel-create-shapes.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-create-shapes.raku').Str;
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
    outer 2000 999 2 Cell
    outer 500 0.5 0 Any
    outer 999 9223372036854776000
    outer 0 7
    outer 1000 10 999
    END

# Not vacuous: the creating loops ran in kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $bails = $line ~~ / 'bails=' (\d+) / ?? +$0 !! 0;
ok $entries >= 3 && $bails >= 1, "the creating loops ran in kernels ($line)";
