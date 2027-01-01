use v6;
use Test;

# #25978: what a `BEGIN` declares by evaluating more source is known to the
# rest of an evaluated unit.

plan 6;

is EVAL(q[BEGIN { EVAL q<role A1 { method m { 1 } }> }; class B1 does A1 { }; B1.m]), 1, 'a role to compose';
is EVAL(q[BEGIN EVAL q<class A2 { method m { 2 } }>; class B2 is A2 { }; B2.m]), 2, 'a class to inherit from';
is EVAL(q[BEGIN { EVAL q<class A3 { }> }; my A3 $x; $x.^name]), 'A3', 'the type of a variable';
is EVAL(q[BEGIN { 'class A4 { }'.EVAL }; sub f(A4 $x) { $x.^name }; f(A4.new)]), 'A4', 'the type of a parameter';

my $recipe = $*TMPDIR.add("begin-evalfile-{$*PID}.raku");
$recipe.spurt: 'role A5 { method m { 5 } }';
LEAVE $recipe.unlink;
is EVAL("BEGIN EVALFILE {$recipe.Str.raku}; class B5 does A5 \{ }; B5.m"), 5, 'by EVALFILE';

throws-like 'class B6 does A6 { }', X::InvalidType, 'a unit without such a BEGIN is judged';
