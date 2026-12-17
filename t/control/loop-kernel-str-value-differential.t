# Loop kernels carry `Str` values in lanes (ADR-22513): `~`, `eq` / `ne`,
# `.chars` and inlined `Str` methods run as leaf helper calls, and a bail
# hands each slot the value its iteration began with before the generic
# rerun. Every shape must leave exactly what the interpreter leaves, and the
# shapes outside the closed list (a user `infix:<eq>`, an `Int` operand of
# `eq`, a `Str` with a role mixed in) must decline.
#
# The fixture runs three ways: kernels on, `MUTSU_KERNEL=off` and
# `MUTSU_JIT=off`. The shapes live in t/fixtures/kernel-str-value-shapes.raku.
use Test;

plan 8;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-value-shapes.raku').Str;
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
is $on-out, $off-out, 'Str-lane kernels on and off agree on every shape';
is $on-out, $nojit-out, 'Str-lane kernels and the interpreter agree on every shape';

# Not vacuous: kernels were compiled and entered, and some bailed.
my $stats = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'compiles=' (\d+) .* 'entries=' (\d+) .* 'bails=' (\d+) / && $0 > 0 && $1 > 0 && $2 > 0,
    "loop kernels were compiled, entered and bailed ($stats)";

# The answers rakudo gives.
my %got = $on-out.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<grow cmp joined-eq graphemes nfc bail bail-chars inline user-eq int-eq mixin-chars>.List,
    ('2001,bbbb', '12000,abx', '1000', '500500,1001,1001', '500',
     '2001,2000,9223372036854777000', '4504500,1,3002,9223372036854777000',
     'abx,2000,9223372036854777000', '2000,2000', '2000', '84000').List,
    'the transcript carries the expected answers';
