use Test;

# The set relations chain with each other and with the comparisons (#24266).

plan 34;

ok  (1,2) ⊆ (2,1) ⊆ (1,2),             '⊆ ⊆';
ok  (1,) ⊂ (1,2) ⊂ (1,2,3),            '⊂ ⊂';
nok (1,) ⊂ (1,2) ⊂ (1,2),              '⊂ ⊂, second link false';
ok  1 ∈ (1,2) ⊆ (1,2,3),               '∈ ⊆';
ok  (1,2,3) ⊇ (1,2) ∋ 1,               '⊇ ∋';
ok  1 (elem) (1,2) (<=) (1,2,3),       'the ASCII spellings';
ok  (1,2) (==) (2,1) (==) (1,2),       '(==) (==)';
ok  1 ∈ set(1,2) ≡ (1,2),              '∈ ≡';
nok 1 ∈ set(1,2) ≢ (1,2),              '∈ ≢';

ok  1 < 2 ∈ (2,3),                     'a comparison before a set relation';
ok  1 ∈ (1,2) == 2,                    'a comparison after a set relation';
ok  1 ∈ (1,2,3) == 3 == 3,             'two comparisons after a set relation';
ok  1 == 1 ∈ (1,2) == 2,               'a set relation between comparisons';
ok  'a' ∈ <a b> ~~ List,               'a smartmatch after a set relation';
nok 1 ∈ (1,2) == True,                 'the Bool of the first link is no operand';
ok  (1 ∈ (1,2)) == True,               'parentheses end a chain';

# Negated links
ok  1 !(elem) (2,3) == 2,              'a negated first link';
ok  5 ∉ (1,2) == 2,                    'a negated glyph first';
nok 5 ∉ (1,2) ∌ 1,                     'two negated glyphs';
nok 1 ∈ (1,2) !== 2,                   'a negated comparison last';
nok 4 ∈ (1,2) !== 3,                   'the negation is only of the last link';
nok 4 ∈ (1,2) !(<=) (5,),              'the same for a negated set relation';

# Negation of the whole chain
is do { my $r = 'no'; $r = 'yes' unless 4 ∈ (1,2) == 3; $r }, 'yes', 'unless';
is (not 4 ∈ (1,2) == 3), True,         'not';

# Evaluation
{
    my $log = '';
    sub v($name, $value) { $log ~= $name; $value }
    ok v('a', 1) ∈ v('b', (1,2)) ⊆ v('c', (1,2,3)), 'operands from calls';
    is $log, 'abc', 'each operand is evaluated once, left to right';
    $log = '';
    nok v('a', 9) ∈ v('b', (1,2)) ⊆ v('c', (1,2,3)), 'a false first link';
    is $log, 'ab', 'the operands after a false link are not evaluated';
}

# Priming
{
    my &member = * ∈ (1,2) == 2;
    is-deeply (member(1), member(4)), (True, False), 'a primed chain';
    my &chain = * ∈ * ⊆ *;
    ok chain(1, (1,2), (1,2,3)), 'a chain with three primed operands';
}

is-deeply (1 ∈ any((1,2),(3,4)) == 2).so, True, 'a junction operand';

ok  EVAL(Q[1 ∈ (1,2) ⊆ (1,2,3)].AST),  'a chain through RakuAST';
nok EVAL(Q[4 ∈ (1,2) !== 3].AST),      'a negated link through RakuAST';
ok  EVAL(Q[(1 ∈ (1,2)) == True].AST),  'parentheses through RakuAST';
