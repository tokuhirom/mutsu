use Test;

# How many operands the routine of a core infix operator takes, and what a
# lone operand is to it (#23540). A reduction spreads its list first; a call
# of the routine does not.

plan 13;

subtest 'a lone list is the operand of a short-circuit or bitwise operator', {
    plan 7;
    is-deeply infix:<&&>((1, 2)), (1, 2), '&&';
    is-deeply infix:<||>((1, 2)), (1, 2), '||';
    is-deeply infix:<//>([0, 3]), [0, 3], '//';
    is-deeply infix:<^^>((1, 2)), (1, 2), '^^';
    is-deeply infix:<xor>((1, 2)), (1, 2), 'xor';
    is-deeply infix:<+&>((1, 2)), (1, 2), '+&';
    is-deeply infix:<xx>((1, 2)), (1, 2), 'xx';
}

subtest 'a lone operand becomes a string', {
    plan 6;
    is-deeply infix:<x>(5), '5', 'x';
    is-deeply infix:<x>((1, 2)), '1 2', 'x of a list';
    is-deeply infix:<~&>(5), '5', '~&';
    is-deeply infix:<~|>((1, 2)), '1 2', '~| of a list';
    is-deeply infix:<~>((1, 2)), '12', '~ joins a list';
    is-deeply infix:<~>(1..3), '123', '~ joins a range';
}

subtest 'a lone operand becomes a truth value', {
    plan 6;
    is-deeply infix:<?&>(5), True, '?&';
    is-deeply infix:<?|>(0), False, '?|';
    is-deeply infix:<%%>(5), True, '%%';
    is-deeply infix:<==>((1, 2)), True, '== compares nothing';
    is-deeply infix:<eqv>((1, 2)), True, 'eqv compares nothing';
    is-deeply infix:<after>((1, 2)), True, 'after compares nothing';
}

subtest 'a lone operand becomes a number', {
    plan 5;
    is-deeply infix:<+>({ a => 1 }), 1, 'a hash';
    is-deeply infix:<+>(4..6), 3, 'a range';
    is-deeply infix:<gcd>(4..6), 3, 'a range for gcd';
    is-deeply infix:<+>(True), 1, 'a Bool';
    is-deeply infix:<+>((7, 8, 9)), 3, 'a list';
}

subtest 'operators that take exactly two operands', {
    my @two = 'cmp' => &infix:<cmp>, 'leg' => &infix:<leg>, '<=>' => &infix:«<=>»,
              '~~' => &infix:<~~>, 'div' => &infix:<div>, 'mod' => &infix:<mod>,
              '..' => &infix:<..>, '=>' => &infix:«=>», '(elem)' => &infix:<(elem)>,
              '(<=)' => &infix:«(<=)»;
    plan 2 * @two;
    for @two -> $p {
        my &op = $p.value;
        throws-like { op(5) }, X::AdHoc,
            message => 'Too few positionals passed; expected 2 arguments but got 1', "$p.key() of one";
        throws-like { op(1, 2, 3) }, X::AdHoc,
            message => 'Too many positionals passed; expected 2 arguments but got 3', "$p.key() of three";
    }
}

subtest 'operators that take at most two operands', {
    my @upto = '+' => &infix:<+>, '%%' => &infix:<%%>, 'x' => &infix:<x>, 'xx' => &infix:<xx>,
               '+&' => &infix:<+&>, 'eq' => &infix:<eq>, '==' => &infix:<==>,
               'before' => &infix:<before>, 'and' => &infix:<and>, 'o' => &infix:<o>;
    plan +@upto;
    for @upto -> $p {
        my &op = $p.value;
        throws-like { op(1, 2, 3) }, X::AdHoc,
            message => 'Too many positionals passed; expected 0 to 2 arguments but got 3', $p.key;
    }
}

subtest 'operators without an identity', {
    my @none = '%' => &infix:<%>, '%%' => &infix:<%%>, 'gcd' => &infix:<gcd>, 'x' => &infix:<x>,
               'xx' => &infix:<xx>;
    plan +@none;
    for @none -> $p {
        my &op = $p.value;
        throws-like { op().sink }, X::NoZeroArgMeaning, $p.key;
    }
}

subtest 'the comma makes a list of its operands', {
    plan 5;
    is-deeply infix:<,>(5), (5,), 'one';
    is-deeply infix:<,>((1, 2)), ((1, 2),), 'one list';
    is-deeply infix:<,>((1, 2), (3, 4)), ((1, 2), (3, 4)), 'two lists';
    is-deeply infix:<,>((1, 2), (3, 4), 5), ((1, 2), (3, 4), 5), 'three operands';
    is-deeply infix:<,>(1..3), (1..3,), 'a range';
}

subtest 'X and Z take any number of lists', {
    plan 6;
    is-deeply infix:<X>(5).List, ((5,),), 'X of one value';
    is-deeply infix:<Z>(1..3).List, ((1, 2, 3),), 'Z of one range';
    is-deeply infix:<Z>((1, 2), (3, 4), (5, 6)).List, ((1, 3, 5), (2, 4, 6)), 'Z of three';
    is-deeply infix:<X>((1, 2), 3, (5, 6)).List, ((1, 3, 5), (1, 3, 6), (2, 3, 5), (2, 3, 6)), 'X of three';
    is-deeply infix:<X>(infix:<X>(1, 2), 3).List, (((1, 2), 3),), 'X keeps the tuples of its left list';
    is-deeply infix:<...>(5).List, (5,), '... of one value';
}

subtest 'junction operators always make a junction', {
    plan 4;
    is infix:<|>(5).raku, 'any(5)', '| of a value';
    is infix:<|>((1, 2)).raku, 'any(1, 2)', '| of a list';
    is infix:<&>(1..3).raku, 'all(1, 2, 3)', '& of a range';
    is infix:<^>(5).raku, 'one(5)', '^ of a value';
}

subtest 'max, min and minmax', {
    plan 5;
    is-deeply infix:<max>(1..3), 3, 'max of a range';
    is-deeply infix:<min>({ a => 1 }), (a => 1), 'min of a hash';
    is-deeply infix:<max>($(1, 2)), $(1, 2), 'an itemized list is one value';
    is-deeply infix:<minmax>(5), 5..5, 'minmax of one value';
    is-deeply infix:<max>(Int), -Inf, 'an undefined value has no place in the order';
}

subtest 'andthen and kin read a lone range', {
    plan 2;
    is-deeply infix:<andthen>(1..3), 3, 'andthen';
    is-deeply infix:<orelse>(1..3), 1, 'orelse';
}

subtest 'o composes callables only', {
    plan 3;
    my &op = &infix:<o>;
    throws-like { op(5) }, X::Multi::NoMatch, 'one value';
    throws-like { op(1, 2) }, X::Multi::NoMatch, 'two values';
    is infix:<o>(* + 1, * * 2)(5), 11, 'two callables';
}
