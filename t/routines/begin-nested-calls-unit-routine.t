use v6;
use Test;

# A BEGIN nested in a routine, a block or a package body reaches the unit's
# top-level routines and the packages its parse composed, as a top-level one
# does: it runs when the parser reaches it, as on rakudo, so it runs before a
# later syntax error (ADR-20414). A routine or package a scope around it
# declares of the same name is that scope's.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub g { 2 }; sub f { BEGIN say g() }; 1 +;'),
    "2\n", 'a BEGIN in a routine calls a unit routine at parse time';

is run-code('class K { method m { 1 } }; sub f { BEGIN say K.m }; 1 +;'),
    "1\n", 'a BEGIN in a routine names a composed unit class at parse time';

is run-code('class K { method m { 1 } }; class C { method x { BEGIN say K.m } }; 1 +;'),
    "1\n", 'a BEGIN in a method names a composed unit class at parse time';

is run-code('sub g { 2 }; sub f { sub g { 3 }; BEGIN say g() }'),
    "3\n", 'a routine of the scope around it shadows the unit one';

is run-code('class K { method m { 1 } }; sub f { my class K { method m { 2 } }; BEGIN say K.m }'),
    "2\n", 'a lexical class of the scope around it shadows the unit one';

is run-code('my $x = 5; sub g { $x }; { my $x = 7; BEGIN say g().raku }'),
    "Any\n", 'the unit routine reads the unit variable, not the shadowing one';

is run-code('my @log; sub g($v) { @log.push($v) }; { BEGIN g(1) }; BEGIN g(2); say @log'),
    "[1 2]\n", 'what the nested BEGIN leaves in a unit variable stays';
