# A `Str` variable appended with `~=` (`$s ~= $sep`) is an append source of a
# loop kernel's `Str` slot, not a `Str` value lane (ADR-22513 D1): `~=` puts a
# read-only check between the variable's read and the append, and the loop
# must still run as one kernel with the generic path's answer.
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-append-source.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off, $) = transcript({ MUTSU_KERNEL => 'off' });

is $on, "41780 3998>3999,<3999>\n", 'the kernel builds the expected string';
is $off, $on, 'the generic path agrees';
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
like $line, /'compiles=1 '/, 'the loop compiles one kernel' or diag $line;
like $line, /'entries=' <[1..9]>/, 'and enters it' or diag $line;
