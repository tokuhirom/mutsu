use v6;
use Test;

plan 8;

my $ast = Q[42 ~~ (subset :: where Int|Str)].AST;
ok $ast.gist.contains('RakuAST::Type::Subset'),
    'read direction keeps an inline subset as a subset declaration';
is EVAL($ast), True, 'EVAL lowers the inline subset term and matches Int';
is EVAL(Q[4.2 ~~ (subset :: where Int|Str)].AST), False,
    'the round trip keeps the subset predicate';
is EVAL(Q[my $s = subset :: of Real where * > 3; 5 ~~ $s].AST), True,
    'the round trip returns the declared subset type object';

my $loose = Q[subset Tail of Int where * > 0 and False;].AST.statements[0].expression;
is $loose.infix.operator, 'and', 'the word logical is outside the subset declaration';
is $loose.left.^name, 'RakuAST::Type::Subset', 'the declaration is the left operand';
is $loose.left.where.infix.operator, '>', 'the WHERE contains only the predicate';
is EVAL(Q[subset ScopedTail of Int where * > 0 and False; 1 ~~ ScopedTail].AST), True,
    'round-tripping preserves the declared type and its predicate';

done-testing;
