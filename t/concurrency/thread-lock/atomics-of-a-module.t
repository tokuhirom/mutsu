use Test;
use lib $*PROGRAM.parent(3).add('lib');
use AtomicsOfAModule;

# An atomic operation in a module's routine works on the module's own variable,
# also when the program that calls it has one of the same name.
plan 29;

my atomicint $counter = 1;
my $held = 2;
my &mine = { $counter⚛++; $held };

is step(), 101, 'a step before the program used its own';
$counter⚛++;
cas($held, 2, 3);
is $counter, 2, "the program's step";
is $held, 3, "the program's cas";

for 1, 2 -> $call {
    my $before = store(10);
    is $before, 10, "a store ($call)";
    is step(), 11, "a step ($call)";
    is step-in-a-block(), 21, "a step in a block ($call)";
    is step-in-threads(), 171, "steps in threads ($call)";
    is swap-held(7), 7, "cas ($call)";
    is swap-block(), 8, "cas with a block ($call)";
    is shadowed(), 2, "a routine's own variable ($call)";
    mine();
    is $counter, 2 + $call, "the program's variable ($call)";
    is $held, 3, "and its other one ($call)";
}

{
    my $counter = 5;
    my $held = 6;
    my &use = { $counter + $held };
    is (step(), swap-held(9)), (172, 9), "a caller's block has the names too";
    is use(), 11, 'and keeps its values';
}
is (Numbered.new.id, Numbered.new.id, Numbered.made), (1, 2, 2), "a class's own variable";
is Numbered.own, 50, "a block in a method takes the method's variable";
is Numbered.in-a-block, 3, "or else the class's";
is-deeply [$counter, $held], [4, 3], 'the program is left alone';
is (1..3).map({ step() }).join(' '), '173 174 175', 'from a map';
is step() + $counter, 180, 'both in one expression';
