use v6;
use Test;

# ADR-20414: a value-form `BEGIN` at the program's top level
# (`my $x = BEGIN f()`) runs when the parser reaches it, as on rakudo. Its
# value is a compile-time constant in its place, and the BEGINs and `use`s
# after it are no longer held for the BEGIN-time prologue. Every expectation
# is what rakudo prints.

plan 12;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my $x = BEGIN say "early"; 1 +;', "early\n", 'a value-form BEGIN',
    'my $x = BEGIN { say "early"; 1 }; 1 +;', "early\n", 'a block value-form BEGIN',
    'my $v = BEGIN 1; BEGIN say "later"; 1 +;', "later\n", 'a statement BEGIN after a value-form one',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

my $sum = BEGIN 1 + 2;
is $sum, 3, 'the value is the one the BEGIN computed';

my @log;
my $c = BEGIN { @log.push: 'begin'; 42 };
is $c, 42, 'a block value';
is @log, ['begin'], 'what the BEGIN did to a unit array is the unit\'s';

my $v = 3;
sub reads-v { $v }
my $at-begin = BEGIN reads-v();
is $at-begin.raku, 'Any', 'a routine the BEGIN calls sees the static state';
is reads-v(), 3, '... and the run-time value afterwards';

my $n = 0;
sub bump { $n++ }
my $was = BEGIN bump();
is $was, 0, 'the value of a routine call';
is $n, 0, 'the initializer runs at its position after the BEGIN';

my $arr = BEGIN [1, 2];
$arr.push: 3;
is $arr, [1, 2, 3], 'a mutable value is the object the BEGIN made';

my $routine = BEGIN sub { 'made at BEGIN time' };
is $routine(), 'made at BEGIN time', 'a routine value';
