# ADR-9291 K1: a loop kernel reads `nqp::getattr_i` / `nqp::getattr_n` and
# answers `nqp::istype` of an object the loop only reads (bound with `:=`, as nqp code binds it, or in a
# plain container) as one layout-slot read. Every shape must print what the
# interpreter prints, and the loops must have run in a kernel.
#
# The shapes live in t/fixtures/nqp-kernel-attr-shapes.raku.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-kernel-attr-shapes.raku').Str;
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

is $on-out.lines.join("\n"), q:to/END/.chomp, 'the expected answers';
    outer 3000
    outer 7000
    outer 500
    outer 11000
    outer 9223372036854776000
    outer 1000 1000 1000 0
    END

# Not vacuous: the reads ran in loop kernels, and the overflow bailed.
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
ok $entries >= 4, "the attribute-read loops ran in kernels ($line)";
