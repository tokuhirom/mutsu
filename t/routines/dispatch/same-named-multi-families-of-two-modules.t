use Test;
use lib 't/lib';
use SameNamedFamily::First;

# Two modules export a multi family of the same name. A module's own calls
# reach its own candidates, whatever the program imported (#23082).

plan 14;

{
    use SameNamedFamily::Second;
    is second-calls(3), 'second 3', "a module's routine calls its own family";
    is second-calls('x'), 'second str', '... every candidate of it';
    is second-maps(1, 2), 'second 1,second 2', '... from a closure';
    is SecondCaller.m(4), 'second 4', '... from a method';
    is first-calls(5), 'first 5', 'the other module calls its own as well';
    is second-family()(6), 'second 6', "the family a module hands out";
    is second-family().candidates.elems, 2, '... holds its own candidates only';
    is fampick(7), 'second 7', "the block's import hides the outer one";
}
is fampick(7), 'first 7', 'outside the block the outer import answers';
is first-calls(8), 'first 8', '... and its module still calls its own';

sub in-routine($a) { use SameNamedFamily::Second; second-calls($a) }
is in-routine(9), 'second 9', 'the import in a routine body';
is in-routine(10), 'second 10', '... on a repeated call';
is (^3).map({ first-calls($_) }).join(','), 'first 0,first 1,first 2', 'called in a loop';
is EVAL('use SameNamedFamily::Second; second-calls(1)'), 'second 1', 'the import in an EVAL';
