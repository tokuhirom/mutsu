use v6;
use Test;

# ADR-20166 slice 3: a top-level `BEGIN` of the program that reaches the
# unit's plain variables runs at parse time over their unit-pad containers,
# which the unit adopts. A closure it makes over a unit variable is the
# variable the program then writes, as on rakudo, where the compile-time pad
# is the run-time one. Every expectation is what rakudo prints.

plan 12;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    # A syntax error after the BEGIN: its output precedes the error only if
    # it ran at parse time.
    my %r = run-code 'my $s = 0; BEGIN { $s = 1; say (1,2).map({ $_ + $s }) }; 1 +;';
    is %r<out>, "(2 3)\n", 'a closure over a unit variable: the BEGIN runs at parse time';
    like %r<err>, /'Missing required term'/, '... before the syntax error is reported';
}

my $x;
my @keep;
BEGIN { $x = 1; @keep.push({ $x }) }
is @keep[0](), 1, 'a closure made at BEGIN time reads the variable';
$x = 5;
is @keep[0](), 5, '... and sees the program writing it later';

my @log;
BEGIN { @log.push('begin'); @keep.push({ @log.join(',') }) }
@log.push('run');
is @keep[1](), 'begin,run', 'an array: the closure sees elements pushed at run time';

my %seen;
BEGIN { %seen<begin> = 1; @keep.push({ %seen.keys.sort.join(',') }) }
%seen<run> = 1;
is @keep[2](), 'begin,run', 'a hash: the closure sees keys added at run time';

my $count;
BEGIN $count++;
BEGIN $count++;
is $count, 2, 'two BEGINs over one variable share its container';

my $named;
BEGIN $named = 'v';
is $named.VAR.name, '$named', 'the container keeps the variable name';

my $init = 7;
BEGIN { @keep.push({ $init }) }
is $init, 7, 'an initializer runs at its position after the BEGIN';
is @keep[3](), 7, '... and the closure made before it sees its value';

my $bound;
BEGIN $bound = 1;
my $alias := $bound;
$alias = 3;
is $bound, 3, 'binding to the variable later reaches the adopted container';

sub reads-x { $x }
is reads-x(), 5, 'a routine reads the same container';
