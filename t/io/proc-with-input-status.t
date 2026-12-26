use v6;
use Test;

# A Proc whose program still reads `.in` answers its status by waiting.

plan 14;

my $p = run($*EXECUTABLE, '-e', '$*IN.slurp; exit 0', :in);
$p.in.close;
ok $p.so, 'a Proc that ended well is true';
is +$p, 0, 'and 0 as a number';
is $p.exitcode, 0, 'exitcode';

$p = run($*EXECUTABLE, '-e', '$*IN.slurp; exit 3', :in);
my $closed = $p.in.close;
ok $closed === $p, '.in.close answers the Proc';
nok $p.so, 'a Proc that failed is false';
is +$p, 3, 'its number is the exit code';
is ($p ?? 1 !! 2), 2, 'in a conditional';
throws-like { $p.sink }, X::Proc::Unsuccessful, 'and it throws when sunk';

throws-like {
    my $q = run($*EXECUTABLE, '-e', '$*IN.slurp; exit 4', :in);
    $q.in.close;
    1
}, X::Proc::Unsuccessful, 'a sunk .in.close throws for a failed program';

$p = run($*EXECUTABLE, '-e', '$*IN.slurp; exit 0', :in);
$p.in.close;
nok !$p, 'the negation';

$p = run('mutsu-no-such-command', :in);
$closed = $p.in.close;
nok $p.so, 'a program that could not start is false';
isnt $p.exitcode, 0, 'with an exit code';
isa-ok $closed, Proc, '.in.close still answers the Proc';

$p = run($*EXECUTABLE, '-e', 'print $*IN.slurp', :in, :out);
$p.in.print('abc');
$p.in.close;
is $p.out.slurp(:close), 'abc', 'output of a program with input';
