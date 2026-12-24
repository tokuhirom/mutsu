use Test;

# `&METAOP_REDUCE_LEFT` and kin (#23540): the routines a reduction is made
# with. Each takes the operator and whether to answer every partial result,
# and returns the routine that reduces a list.

plan 6;

subtest 'METAOP_REDUCE_LEFT', {
    plan 5;
    my &minus = METAOP_REDUCE_LEFT(&infix:<->);
    is minus(10, 3, 2), 5, 'folds from the left';
    is minus((10, 3, 2)), 5, 'reads a lone list';
    is minus(7), 7, 'one element';
    is-deeply METAOP_REDUCE_LEFT(&infix:<+>, True)(1, 2, 3).List, (1, 3, 6), 'triangle';
    is METAOP_REDUCE_LEFT(-> $a, $b { "($a$b)" })(1, 2, 3), '((12)3)', 'a block';
}

subtest 'METAOP_REDUCE_RIGHT', {
    plan 3;
    is METAOP_REDUCE_RIGHT(&infix:<**>)(2, 3, 2), 512, 'folds from the right';
    is METAOP_REDUCE_RIGHT(-> $a, $b { "($a$b)" })(1, 2, 3), '(1(23))', 'a block';
    is-deeply METAOP_REDUCE_RIGHT(&infix:<->, True)(5, 3, 1).List, (1, 2, 3), 'triangle';
}

subtest 'METAOP_REDUCE_CHAIN', {
    plan 3;
    is-deeply METAOP_REDUCE_CHAIN(&infix:«<»)(1, 2, 3), True, 'each pair holds';
    is-deeply METAOP_REDUCE_CHAIN(&infix:«<»)(1, 3, 2), False, 'one does not';
    is-deeply METAOP_REDUCE_CHAIN(&infix:«<», True)(1, 2, 2, 3).List, (True, True, False, False), 'triangle';
}

subtest 'METAOP_REDUCE_LIST', {
    plan 2;
    is METAOP_REDUCE_LIST(&infix:<max>)(3, 9, 4), 9, 'one call with every operand';
    is-deeply METAOP_REDUCE_LIST(&infix:<max>, True)(3, 9, 4).List, (3, 9, 9), 'triangle';
}

subtest 'METAOP_REDUCE_LISTINFIX', {
    plan 1;
    is-deeply METAOP_REDUCE_LISTINFIX(&infix:<Z>)((1, 2), (3, 4), (5, 6)).List,
        ((1, 3, 5), (2, 4, 6)), 'one call with every list';
}

is &METAOP_REDUCE_LEFT.name, 'METAOP_REDUCE_LEFT', 'a routine value';
