# A loop that reads and stores one array (`@a[$i] = @a[$i] + 1`) runs as a
# loop kernel when its store ends the iteration: its reads see the array as
# it is now, a bail before the store reruns the iteration generically, and
# the answers match the generic path and rakudo.
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-live-array.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off, $) = transcript({ MUTSU_KERNEL => 'off' });

is $on, "1 998 10010000\n49995001\n5001 10001\n9223372036854777999\n2999\n8997000\n",
    'the loops answer as rakudo';
is $off, $on, 'the generic path agrees';
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
like $line, /'compiles=' <[5..9]>/, 'the live loops compile kernels' or diag $line;
like $line, /'bails=' <[1..9]>/, 'and the overflow bails' or diag $line;
