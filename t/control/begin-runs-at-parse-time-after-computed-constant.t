use v6;
use Test;

# A top-level term constant whose initializer is computed runs that
# initializer when the parser reaches it, as rakudo computes a constant at
# compile time (ADR-20414): a later BEGIN then runs at parse time too, ahead
# of a later syntax error, and reads the constant's value.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

is run-code('constant SIX = 6 * 7; BEGIN say SIX; 1 +;')[0],
    "42\n", 'a BEGIN after a computed constant runs at parse time and reads it';

is run-code('sub f { say "f"; 10 }; constant KF = f(); BEGIN say "begin"; say KF')[0],
    "f\nbegin\n10\n", 'the initializer runs once, ahead of a later BEGIN';

is run-code('constant P = 3; constant Q = P * 2; BEGIN say Q; 1 +;')[0],
    "6\n", 'a computed constant reads an earlier one';

is run-code('my @log; constant KL = @log.push(1).elems; BEGIN @log.push(2); say @log')[0],
    "[1 2]\n", 'what the initializer leaves in a unit variable stays';

is run-code('constant RX = rx/a+/; BEGIN say "begin"; say so "aaa" ~~ RX')[0],
    "begin\nTrue\n", 'a regex constant';

like run-code('constant KD = die "boom"; say "never"')[1],
    /boom/, 'an initializer that throws fails the compile';
