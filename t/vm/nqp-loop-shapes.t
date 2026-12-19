# ADR-9291 D1/D2: a native-int `nqp::` comparison in a condition and the
# native-int `add_i` / `sub_i` / `mul_i` compile to the Raku infix, and a sunk
# `nqp::while` / `nqp::until` compiles to the `while` statement, which loop
# kernels enter. Every shape must print what the jump loop and the generic
# `nqp::` ops print.
#
# The fixture runs four ways: lowering on, `MUTSU_NQP_TYPED_OPS=off`,
# `MUTSU_NQP_WHILE_LOOP=off` and `MUTSU_KERNEL=off`. The shapes live in
# t/fixtures/nqp-loop-shapes.raku.
use Test;

plan 8;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-loop-shapes.raku').Str;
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
my ($typed-code, $typed-out) = transcript({ MUTSU_NQP_TYPED_OPS => 'off' });
my ($loop-code, $loop-out) = transcript({ MUTSU_NQP_WHILE_LOOP => 'off' });
my ($kernel-code, $kernel-out) = transcript({ MUTSU_KERNEL => 'off' });

is $on-code, 0, 'the fixture runs clean with the lowering on' or diag $on-err;
is $typed-code + $loop-code + $kernel-code, 0, 'the fixture runs clean with each switch off';
is $on-out, $typed-out, 'typed nqp ops agree with the generic ops';
is $on-out, $loop-out, 'the while-statement form agrees with the jump loop';
is $on-out, $kernel-out, 'loop kernels agree with the interpreter';

is $on-out.lines.join("\n"), q:to/END/.chomp, 'the expected answers';
    outer 1000 499500
    outer 0 0
    outer 1002
    outer 1000 500
    outer 500 501 499 500 1 1
    -9223372036854775808 9223372036854775807 -2
    2147483642 -2 -10 4
    Int 1 Int 0
    outer 5
    outer 300
    outer returned 700
    outer fell through 10
    END

# Not vacuous: the loops ran natively, in a loop kernel or a TRIR routine.
my $kernel = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $trir = $on-err.lines.first(*.contains('trir:')) // '';
my $kernel-entries = $kernel ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
my $trir-completed = $trir ~~ / 'completed=' (\d+) / ?? +$0 !! 0;
ok $kernel-entries + $trir-completed > 0, "the nqp loops ran natively ($kernel; $trir)";
