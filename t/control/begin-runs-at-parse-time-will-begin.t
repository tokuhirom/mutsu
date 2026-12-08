use v6;
use Test;

# ADR-20414: a `will begin` of a plain top-level variable and a bare
# `BEGIN my $x` with no initializer run when the parser reaches them, as on
# rakudo. `$_` in a `will begin` is the variable's unit-pad container, which
# the declaration adopts. Every expectation is what rakudo prints.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after it: its output precedes the error only if it ran at
# parse time.
for (
    'my $x will begin { say "early" }; 1 +;', "early\n", 'a will begin',
    'my $x will begin { 1 }; BEGIN say "later"; 1 +;', "later\n", 'a BEGIN after a will begin',
    'BEGIN my $x; BEGIN say "later"; 1 +;', "later\n", 'a BEGIN after a bare BEGIN my $x',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

{
    my %r = run-code 'say "run"; my $x will begin { die "boom" };';
    is %r<out>, '', 'a will begin that dies fails the compile';
    like %r<err>, /boom/, '... with its error';
}

my $w will begin { $_ = 3 };
is $w, 3, 'a will begin assigns the variable\'s container';

my @a will begin { .push(1, 2) };
is @a, [1, 2], 'a will begin pushes onto the array';

BEGIN my $s;
BEGIN $s = 4;
is $s, 4, 'a bare BEGIN my $s is the unit\'s variable';

BEGIN my $d;
is $d.raku, 'Any', '... which holds its default';
