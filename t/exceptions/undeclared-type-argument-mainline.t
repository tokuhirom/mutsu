use Test;

# #20068: an undeclared name used as a type argument in the program's own
# unit (`my Array[Numerix] $x`) is rejected before anything runs, as in
# `EVAL`. rakudo raises it while parsing, so it is reported alone, ahead of the
# unit's other undeclared routines. Expectations are rakudo 2026.11's.

plan 9;

sub run-snippet(Str:D $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

{
    my ($out, $err) = run-snippet 'my Array[Numerix] $x; say "ran"';
    is $out, '', 'an undeclared type argument stops the program';
    is $err, "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    Numerix used at line 1\n\n",
        '... as an undeclared routine';
}

is run-snippet("say 1;\nmy Array[Numerix] \$x;")[1],
    "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    Numerix used at line 2\n\n",
    'the line of the use';
is run-snippet('zork(); my Array[Numerix] $x')[1],
    "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    Numerix used at line 1\n\n",
    'reported alone, ahead of an undeclared routine';
like run-snippet('sub f(Array[Nope] $a) { }; say "ran"')[1], /'Nope used at line 1'/,
    'a parameter type argument';

# Declared and parametric names stay quiet.
is run-snippet('class Numerix { }; my Array[Numerix] $x; say "ok"')[0], "ok\n", 'a declared class';
is run-snippet('subset Pos of Int where * > 0; my Array[Pos] $a; say "ok"')[0], "ok\n", 'a subset';
is run-snippet('role R[::T] { has Array[T] $.x }; say "ok"')[0], "ok\n", 'a type capture';

try EVAL "say 1;\nmy Array[Numerix] \$x";
is $!.message, "Undeclared routine:\n    Numerix used at line 2\n", 'EVAL reports the line too';
