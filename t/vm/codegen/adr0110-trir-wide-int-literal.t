# An integer literal of any width is a native `int` operand beside one, as in
# Rakudo 2026.11: `-> int $a { $a + 9223372036854775807 }` wraps, on both the
# TRIR path and the untyped one. (Earlier Rakudos promoted for a literal wider
# than 32 bits, #9234 / #9270.)
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-wide-int-literal.raku').Str;

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({});
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

# Checked against rakudo.
is $on-out, q:to/END/ x 2, 'the transcript is rakudo\'s';
    plus-max=-9223372036854775808
    plus-wide=-9223372034707292161
    max-plus=-9223372036854775808
    minus-wide=9223372034707292159
    times-wide=-4294967296
    cmp-wide=lt ge
    plus-one=-9223372036854775808
    plus-param=-9223372036854775808
    times-three=9223372036854775805
    one-plus=-9223372036854775808
    minus-narrow=9223372034707292161
    into-native=-9223372036854775808
    END
