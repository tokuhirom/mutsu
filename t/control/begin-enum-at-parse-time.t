use v6;
use Test;

# A plain enum of the program's top level is made when the parse reaches it,
# as on rakudo, so a later BEGIN reaches its type and its values at parse
# time (ADR-20414, #20166). A trailing syntax error shows that the BEGIN ran
# before the parse finished.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('enum E <a b>; BEGIN say b.value; 1 +;'), "1\n",
    'a BEGIN reads an enum value at parse time';
is run-code('enum F (x => 1, y => 2); BEGIN say F.enums; 1 +;'), "Map.new((x => 1, y => 2))\n",
    'and the enum type, with explicit values';
is run-code('enum Day <Mon Tue>; BEGIN say Mon ~~ Day; 1 +;'), "True\n",
    'a value smartmatches its enum';
is run-code('enum E <a b>; { my $b = 3; BEGIN say $b }; say b'), "(Any)\nb\n",
    'a scope variable of a value\'s name is still the variable';

enum E <a b c>;
my $v = BEGIN b;
ok $v === b, 'the value a BEGIN saw is the value the program sees';
is $v.WHICH, b.WHICH, '... with the same identity';
is E.enums.keys.sort.join(','), 'a,b,c', 'the unit keeps the enum';
my $p = BEGIN c.pred;
is $p.key, 'b', 'a method of the value at BEGIN time';
