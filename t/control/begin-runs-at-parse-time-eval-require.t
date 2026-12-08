use v6;
use Test;

# ADR-20414 A2: a top-level `BEGIN` of the program that reaches names only
# at run time -- an `EVAL` of source text, a `require`, a symbolic lookup --
# runs at parse time once the unit has declared things, against the unit pad:
# the variables, routines, packages and `require` stubs declared ahead of it.
# A name declared after it is undeclared, as on rakudo. Every expectation is
# what rakudo prints.

plan 13;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my $x = 5; BEGIN say EVAL q[$x]; 1 +;', "(Any)\n",
        'an EVAL sees a unit variable in its static state',
    'sub f { 7 }; BEGIN say EVAL q[f()]; 1 +;', "7\n",
        'an EVAL calls a unit routine',
    'class K { method m { 4 } }; BEGIN say EVAL q[K.m]; 1 +;', "4\n",
        'an EVAL names a unit class',
    'my $x = 5; BEGIN say (try require Zzz::Nope) // "nope"; 1 +;', "nope\n",
        'a require that fails',
    'my $x; BEGIN { require Test <&ok>; ok 1, "req" }; 1 +;', "ok 1 - req\n",
        'a require that imports',
    'my $x; try require Zzz; BEGIN say Zzz.^name; 1 +;', "Zzz\n",
        'the stub package of an earlier require',
    'my $x; BEGIN say (try EVAL q[later()]) // $!.^name; sub later { 1 }; 1 +;',
        "X::Undeclared::Symbols\n", 'a routine declared after it is not there yet',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

# What the BEGIN does through the EVAL is the unit's.
{
    my $x = 5;
    my $seen;
    BEGIN { $x = 3; $seen = EVAL(q[$x]) }
    is $seen, 3, 'an EVAL reads what the BEGIN wrote to the pad container';
    is $x, 5, '... which the unit initializes at run time';
}

{
    my @log;
    BEGIN EVAL q[@log.push: 'begin'];
    is @log, ['begin'], 'an EVAL pushes to a unit array the unit keeps';
}

my $s;
try require Zzz::Stub;
BEGIN try EVAL q[$s = Zzz::Stub];
is $s.gist, '(Stub)', 'an EVAL sees the stub package of an earlier require';

class Adds { }
BEGIN EVAL q[Adds.^add_method('m', method { 42 })];
is Adds.m, 42, 'an EVAL changes a unit class through its metaobject';
