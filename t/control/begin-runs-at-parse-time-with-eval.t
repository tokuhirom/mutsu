use v6;
use Test;

# ADR-20166: a top-level `BEGIN` of the program that `EVAL`s code (or reads
# `$!`/`$/`, or reaches a name symbolically) runs at parse time while the
# unit has declared nothing yet. Such code can then only find imports and
# core names, at parse time as in the prologue. Once the unit has declared
# something, it waits for the prologue as before. Every expectation is what
# rakudo prints.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'BEGIN { say EVAL "1 + 2" }; 1 +;', "3\n", 'an EVAL of a literal',
    'BEGIN { try { EVAL q[die "x"] }; say $!.^name }; 1 +;', "X::AdHoc\n", 'an EVAL that dies, under try',
    'BEGIN { "ab" ~~ /b/; say ~$/ }; 1 +;', "b\n", 'a match setting $/',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

{
    my %r = run-code 'use Test; BEGIN plan 1; BEGIN { say EVAL q[2 * 3] }; 1 +;';
    like %r<out>, /^ "1..1\n6\n" /, 'after a parse-time import: the BEGIN runs at parse time';
}

{
    # After a declaration, an EVAL'd string could name it: such a BEGIN
    # still runs (in the prologue).
    my %r = run-code 'sub f { 7 }; BEGIN { say EVAL q[f()] }; say "run";';
    is %r<out>, "7\nrun\n", 'an EVAL in a BEGIN after a declaration still runs';
}

my $from-begin = BEGIN EVAL q[10 + 1];
is $from-begin, 11, 'a value-form BEGIN EVAL keeps its value';

{
    # A BEGIN block has its own `$!`: what its `try` set does not reach the
    # unit's.
    my %r = run-code 'BEGIN { try EVAL q[die "x"] }; say $!.^name;';
    is %r<out>, "Nil\n", 'the unit $! is not the one a parse-time BEGIN set';
}
