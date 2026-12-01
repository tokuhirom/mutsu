# A loop kernel's append-only `Str` slot takes non-literal appends (#19751):
# an Int's decimal text, `Str` constants around an Int, and another `Str`
# slot's text. Each must leave exactly what the generic loop leaves, including
# after a bail, and a composing source text must fall back per append.
#
# The fixture runs three ways: kernels on, `MUTSU_KERNEL=off` and
# `MUTSU_JIT=off`. The shapes live in
# t/fixtures/kernel-str-append-operand-shapes.raku.
use Test;

plan 8;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-append-operand-shapes.raku').Str;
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
my ($nojit-code, $nojit-out) = transcript({ MUTSU_JIT => 'off' });

is $on-code, 0, 'the fixture runs clean with kernels on' or diag $on-err;
is $off-code, 0, 'the fixture runs clean with kernels off';
is $nojit-code, 0, 'the fixture runs clean with the JIT off';
is $on-out, $off-out, 'operand appends with kernels on and off agree on every shape';
is $on-out, $nojit-out, 'operand appends with kernels and the interpreter agree on every shape';

# Not vacuous: kernels were compiled and entered, and one bailed.
my $stats = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'compiles=' (\d+) .* 'entries=' (\d+) .* 'bails=' (\d+) / && $0 > 0 && $1 > 0 && $2 > 0,
    "loop kernels were compiled, entered and bailed ($stats)";

my %got = $on-out.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<int neg key wrap sep mixed combining both bail self>.List,
    ('10890,29982999', '1882,-300-299-298', '8890,k1998k1999', '10890,<1998><1999>',
     '10890,1998, 1999, ', '30780,2998>2999,<2999>', '1,40', '45150,301',
     '580,1267650600228229401496703205376', '2048').List,
    'the transcript carries the expected answers';
