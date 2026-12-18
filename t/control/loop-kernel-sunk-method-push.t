# `@a.push($v);` written as a statement sinks a method call's value
# (`SinkPopKeepProxy`, #22297). A kernel value is never a Proxy, so the loop
# still runs as one loop kernel, with the generic path's answer.
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-sunk-method-push.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off, $) = transcript({ MUTSU_KERNEL => 'off' });

is $on, "20000 3 0 9990000\n", 'the pushes leave the expected array';
is $off, $on, 'the generic path agrees';
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
like $line, /'compiles=1 '/, 'the loop compiles one kernel' or diag $line;
like $line, /'entries=' <[1..9]>/, 'and enters it' or diag $line;
