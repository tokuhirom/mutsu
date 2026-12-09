use v6;
use Test;

# A BEGIN that calls a unit routine naming a type or an enum value the parse
# made (a subset, an enum, a class) runs at parse time: the routine is
# installed for it, as rakudo has installed it by then (ADR-20414, #20166). A
# trailing syntax error shows that the BEGIN ran before the parse finished.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('subset Odd of Int where * % 2; sub f(Odd $x) { $x }; BEGIN say f(3); 1 +;'), "3\n",
    'a routine with a subset-typed parameter';
is run-code('subset Odd of Int where * % 2; sub f(Odd $x) { $x }; BEGIN say (try f(4)) // "rejected"; 1 +;'),
    "rejected\n", '... which checks its argument';
is run-code('subset Odd of Int where * % 2; sub f(--> Odd) { 3 }; BEGIN say f(); 1 +;'), "3\n",
    'a routine with a subset return type';
is run-code('subset Odd of Int where * % 2; sub f($x) { $x ~~ Odd }; BEGIN say f(3); 1 +;'), "True\n",
    'a routine that names the subset in its body';
is run-code('enum E <a b>; sub f { b.value }; BEGIN say f(); 1 +;'), "1\n",
    'a routine that names an enum value';
is run-code('class K { method m { 1 } }; sub f { K.m }; BEGIN say f(); 1 +;'), "1\n",
    'a routine that names a class';

subset Even of Int where * %% 2;
sub halve(Even $x) { $x div 2 }
my $half = BEGIN halve(8);
is $half, 4, 'the value the BEGIN computed';
is halve(6), 3, 'the program calls the routine it adopted';
