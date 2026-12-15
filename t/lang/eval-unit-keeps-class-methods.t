use Test;

# An EVAL'd unit snapshots the caller's classes and their method rows, and
# restores the rows of a class the unit removed. Only classes that have user
# methods are snapshotted; these pin that the rest keep working.

plan 7;

class Outer { method greet { 'outer' } }

is EVAL('class InEval { method hi { "in-eval" } }; InEval.hi'), 'in-eval',
    'a class declared in an EVAL dispatches its method there';
is Outer.greet, 'outer', 'a caller class keeps its method after an EVAL';
is EVAL('Outer.greet'), 'outer', 'a caller class method is callable inside an EVAL';

for ^3 -> $i {
    EVAL "class Loop$i \{ method n \{ $i \} \}";
}
is Outer.greet, 'outer', 'several EVALs leave the caller class method in place';

my $r = try EVAL 'class Dies { method k { 1 } }; die "boom"';
nok $r.defined, 'an EVAL that dies returns nothing';
is Outer.greet, 'outer', 'the caller class method survives a dying EVAL';

is 42.Str, '42', 'a built-in class method still dispatches';
