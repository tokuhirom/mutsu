use v6;
use Test;

# ADR-20166 slice 4: a top-level `BEGIN` of the program that calls the
# program's own routines runs at parse time. The routines it calls, and the
# ones those call, are installed first, as rakudo has installed each by the
# time its parser goes on; their unit variables are unit-pad containers the
# unit adopts (slice 3). Every expectation is what rakudo prints.

plan 13;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'sub g { 1 }; BEGIN say g(); 1 +;', "1\n", 'a closed routine',
    'sub g($x) { $x * 2 }; BEGIN say g(3); 1 +;', "6\n", 'a routine with a parameter',
    'sub g { h() }; sub h { 2 }; BEGIN say g(); 1 +;', "2\n", 'a routine calling another unit routine',
    'sub fact($n) { $n <= 1 ?? 1 !! $n * fact($n - 1) }; BEGIN say fact(5); 1 +;', "120\n",
        'a recursive routine',
    'my $v = 3; sub g { $v }; BEGIN say g(); 1 +;', "(Any)\n",
        'a routine over a unit variable sees it in its static state',
    'sub g { 1 }; BEGIN say &g.name; 1 +;', "g\n", 'the routine as a value',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

{
    my %r = run-code 'sub g { 1 }; BEGIN say g(); 1 +;';
    like %r<err>, /'Missing required term'/, '... before the syntax error is reported';
}

# The unit adopts the routines and the variables they reach.
my $v = 3;
sub reads-v { $v }
my $at-begin = BEGIN reads-v();
is $at-begin.raku, 'Any', 'at BEGIN time the variable is in its static state';
is reads-v(), 3, 'at run time the routine reads the initialized variable';
$v = 9;
is reads-v(), 9, '... and every later write';

my @log;
sub add($x) { @log.push($x) }
BEGIN add('begin');
add('run');
is @log.join(','), 'begin,run', 'a routine filling a unit array at BEGIN and at run time';

my $n = 0;
sub bump { $n++ }
BEGIN bump();
BEGIN bump();
is $n, 0, 'the initializer runs at its position after the BEGINs';
bump();
is $n, 1, '... and the routine then counts from it';
