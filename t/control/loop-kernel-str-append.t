# A loop kernel carries a `Str` slot the body only appends literals to
# (`$s ~= 'x'`, ADR-19681): the run holds the slot's buffer (D6), the kernel's word
# is its byte length, and a bail truncates the bailed iteration's appends off
# before the generic rerun. It must leave exactly what the generic loop
# leaves, and refuse every shape it cannot undo or that reads the string.
#
# The fixture runs three ways: kernels on, `MUTSU_KERNEL=off` and
# `MUTSU_JIT=off`. The shapes live in t/fixtures/kernel-str-append-shapes.raku.
use Test;

plan 8;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-append-shapes.raku').Str;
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
is $on-out, $off-out, 'Str-slot kernels on and off agree on every shape';
is $on-out, $nojit-out, 'Str-slot kernels and the interpreter agree on every shape';

# Not vacuous: kernels were compiled and entered, and one bailed.
my $stats = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'compiles=' (\d+) .* 'entries=' (\d+) .* 'bails=' (\d+) / && $0 > 0 && $1 > 0 && $2 > 0,
    "loop kernels were compiled, entered and bailed ($stats)";

my %got = $on-out.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<plain reassign bail snow widths combine alias int-seed undef-seed typed reads captured mixed nested two-slots polls while>.List,
    ('5000', '6001', '300,1267650600228229401496703205376', '1001,1001,é☃☃', '9000,9000,é☃é', '1,40',
     'a,2001', '2001,5x', '2000', '2000', '2001000', '2000', '3000,4498500', '6000', '3000,6001,byz', '40001,ababab', '3000').List,
    'the transcript carries the expected answers';
