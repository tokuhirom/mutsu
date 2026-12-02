use Test;

# ADR-8751 stage 2 (#8751): a block-scoped `use` binds an imported multi
# family of a user operator that is no built-in one (`infix:<+/+>`,
# `prefix:<¬>`) in the block's lexical import set, like a plain multi. Code
# the block encloses keeps it after the block exited; a callee written
# outside the block does not see it while the block runs; a multi of the
# operator the block declares itself still merges with the import.
plan 14;

use lib 't/lib';

sub sees-infix { (try EVAL q[1 +/+ 'a']) // 'no infix' }
sub sees-prefix { (try EVAL q[¬1]) // 'no prefix' }

my &later-infix;
my &later-prefix;
{
    use UseInBlockUserOperators;
    is (1 +/+ 'x'), 'op-int-str 1 x', 'the infix family dispatches in the block';
    is ('y' +/+ 2), 'op-str-int y 2', 'over every imported candidate';
    is ([+/+] 3, 'z'), 'op-int-str 3 z', 'its reduction';
    is ((1, 2) >>+/+>> 'm'), 'op-int-str 1 m op-int-str 2 m', 'its hyper';
    is ¬5, 'neg-int 5', 'the prefix family dispatches in the block';
    is ¬'s', 'neg-str s', 'over every imported candidate';
    is &infix:<+/+>(8, 'v'), 'op-int-str 8 v', 'the family\'s &name value';
    is sees-infix(), 'no infix',
        'a callee written outside the block does not see the infix';
    is sees-prefix(), 'no prefix',
        'nor the prefix';
    &later-infix = -> { 4 +/+ 'w' };
    &later-prefix = -> { ¬7 };
}
is later-infix(), 'op-int-str 4 w', 'a closure keeps the infix family after the block';
is later-prefix(), 'neg-int 7', 'and the prefix family';
is ((try EVAL q[2 +/+ 'b']) // 'gone'), 'gone', 'the infix is gone after the block';

{
    use UseInBlockUserOperators;
    multi sub infix:<+/+>(Rat $a, Rat $b) { "block-rat" }
    is (0.5 +/+ 0.25), 'block-rat', 'a block\'s own candidate of the operator';
    is (2 +/+ 'q'), 'op-int-str 2 q', 'merges with the imported family';
}
