use Test;
use lib $?FILE.IO.parent(2).add('lib');
use PrivateOps::Own;

# A `multi` operator that a file without a package declaration does not export
# is that file's own: its code calls it, and nobody else sees it.

plan 25;

is own-infix(1, 2), 'own 1 2', 'an infix in the file that declares it';
is own-prefix(3), 'pre 3', 'a prefix';
is own-reduce(1, 2), 'own 1 2', 'in a reduction';
is own-code(), 'own 1 2', 'as a code object';
is own-hyper(), 'own 1 3|own 2 4', 'in a hyper';
is own-eval('3 zz 4'), 'own 3 4', 'in an EVAL of that file';
is own-eval('¤5'), 'pre 5', 'a prefix in an EVAL of that file';
is (try own-infix('x', 'y')) // 'none', 'none', 'no other candidate takes the call';
is (try EVAL '1 zz 2') // 'none', 'none', 'an EVAL here does not know the operator';

{
    use PrivateOps::Exported;
    is 1 zz 2, 'exported 1 2', 'an operator of the name imported from another module';
    is own-infix(1, 2), 'own 1 2', '... leaves the private one alone';
    is zork(1, 2), 'exported zork 1 2', 'a routine of the name imported from another module';
    is own-zork(1, 2), 'zork 1 2', '... leaves the private one alone';
}

{
    sub infix:<zz>($a, $b) { 'mine' }
    is 1 zz 2, 'mine', 'a plain operator declared here';
    is own-infix(1, 2), 'own 1 2', '... is not the one the module calls';
    is own-eval('1 zz 2'), 'own 1 2', '... nor the one its EVAL calls';
}

{
    multi infix:<zz>($a, $b) { 'multi mine' }
    is 1 zz 2, 'multi mine', 'a multi operator declared here';
    is EVAL('1 zz 2'), 'multi mine', '... in an EVAL';
    is own-infix(1, 2), 'own 1 2', '... does not join the module\'s';
}

is own-infix(1, 2), 'own 1 2', 'the private operator after those blocks';

is EVAL(q:to/CODE/), 'mine|zork 1 2', 'a plain routine at the top of a unit';
    use PrivateOps::Own;
    sub zork($a, $b) { 'mine' }
    zork(1, 2) ~ '|' ~ own-zork(1, 2)
    CODE

is EVAL(q:to/CODE/), 'one|zork 1 2', 'a proto at the top of a unit';
    use PrivateOps::Own;
    proto zork(|) {*}
    multi zork($a) { 'one' }
    zork(1) ~ '|' ~ own-zork(1, 2)
    CODE

is EVAL(q:to/CODE/), 'exported zork 1 2|zork 1 2', 'an import at the top of a unit';
    use PrivateOps::Own;
    use PrivateOps::Exported;
    zork(1, 2) ~ '|' ~ own-zork(1, 2)
    CODE

is (await (^4).map: { start own-infix($_, 1) }).join(','),
    'own 0 1,own 1 1,own 2 1,own 3 1', 'in threads';

is own-zork(3, 4), 'zork 3 4', 'the private routine in the end';
