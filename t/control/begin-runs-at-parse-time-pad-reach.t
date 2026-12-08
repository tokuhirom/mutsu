use v6;
use Test;

# ADR-20414: more BEGIN shapes run at parse time against the unit pad.
# - A value-form BEGIN that ends with one of the unit's variables hands out
#   that variable's pad container, which the unit adopts.
# - A value-form BEGIN in a block runs too.
# - An EVAL of literal text reaches only the pad entries the text names, so
#   a unit routine the BEGIN never names need not be installable.
# - A bare `BEGIN my @a` / `BEGIN my %h` with no initializer declares at
#   parse time.
# Every expectation is what rakudo prints.

plan 10;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my $x = 1; my $r := BEGIN { say "early"; $x }; 1 +;', "early\n",
        'a value-form BEGIN handing out a unit variable',
    '{ my $v = BEGIN { say "early"; 1 } }; 1 +;', "early\n", 'a value-form BEGIN in a block',
    'sub r(Str $c) { run $*EXECUTABLE, "-e", $c }; BEGIN say EVAL q[10 + 1]; 1 +;', "11\n",
        'an EVAL of literal text beside a routine it does not name',
    'BEGIN my @log; BEGIN say "early"; 1 +;', "early\n", 'a BEGIN after a bare BEGIN my @log',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

my $x = 1;
my $r := BEGIN { $x };
$x = 9;
is $r, 9, 'a bound BEGIN value is the variable\'s container';

my @a = 1;
my $ra = BEGIN { @a };
@a.push(2);
is $ra, [1, 2], 'an array BEGIN value is the unit\'s array';

my $c = 0;
{
    $c = BEGIN { 41 } + 1;
}
is $c, 42, 'a value-form BEGIN in a block gives its value';

sub uses-run(Str $c) { run $*EXECUTABLE, '-e', $c }
my $from-eval = BEGIN EVAL q[10 + 1];
is $from-eval, 11, 'a literal EVAL in a value-form BEGIN';

BEGIN my @log;
BEGIN @log.push: 'begin';
is @log, ['begin'], 'a bare BEGIN my @log is the unit\'s array';

BEGIN my %seen;
BEGIN %seen<a> = 1;
is %seen, {a => 1}, 'a bare BEGIN my %seen is the unit\'s hash';
