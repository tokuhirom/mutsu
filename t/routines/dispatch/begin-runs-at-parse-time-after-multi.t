use v6;
use Test;

# ADR-20414: a `multi` or `proto` of the program is no BEGIN-time prologue
# effect for a `BEGIN` after it that does not name it: such a `BEGIN` runs at
# parse time. One that calls the candidate by its name, or uses an operator
# the unit extends, still sees the unit's candidates. Every expectation is what
# rakudo prints.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'multi sub f(Int) { 1 }; BEGIN say "early"; 1 +;', "early\n", 'a BEGIN after a multi',
    'proto sub g(|) {*}; multi sub g(Int) { 2 }; BEGIN say "early"; 1 +;', "early\n",
        'a BEGIN after a proto and its multi',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

multi sub named(Int) { 'int' }
my $named;
BEGIN $named = named(1);
is $named, 'int', 'a BEGIN calling the multi by its name sees it';

proto sub pr(|) {*}
multi sub pr(Str) { 'str' }
my $pr;
BEGIN $pr = pr('x');
is $pr, 'str', 'so does one calling a proto';

multi sub infix:<+>(Str $a, Str $b) { 'cat' }
my $plus;
BEGIN $plus = 'a' + 'b';
is $plus, 'cat', 'a BEGIN using an operator the unit extends sees the candidate';

multi sub say(Str $x) { print "mine\n" }
my $said;
BEGIN { $said = True; say 'x' }
ok $said, 'a BEGIN calling a core routine the unit extends ran';

my $plain;
BEGIN $plain = 42;
is $plain, 42, 'a BEGIN naming nothing of them runs as before';
