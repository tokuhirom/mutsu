use Test;

# The `S` (sequential) metaoperator over `&&` and the junction infixes
# (#22721): `S&&`, `S&`, `S|` and `S^` parse at the precedence of their base
# operator, and `.AST` wraps them in `RakuAST::MetaInfix::Sequence`.

plan 13;

is 5 S&& 6, 6, 'S&& returns the last operand when all are true';
is 0 S&& 6, 0, 'S&& short-circuits on a false left operand';
is (1 S| 2).raku, any(1, 2).raku, 'S| builds an any junction';
is (1 S& 2).raku, all(1, 2).raku, 'S& builds an all junction';
is (1 S^ 2).raku, one(1, 2).raku, 'S^ builds a one junction';
is (1 S| 2 S| 3).raku, any(1, 2, 3).raku, 'S| is list-associative';
ok ?(1 S& 2 S& 3), 'S& is list-associative';
my $x = '';
ok ?('a' ~~ { $x ~= 'b'; True } S& { $x ~= 'c'; True }), 'S& of two blocks';
is $x, 'bc', 'S& runs its operands left to right';
is (1 S| 2 && 3).raku, '3', 'S| binds tighter than &&';

my $ast = Q{1 S| 2}.AST.statements[0].expression;
isa-ok $ast.infix, RakuAST::MetaInfix::Sequence, '.AST wraps S| in MetaInfix::Sequence';
is EVAL(Q{5 S&& 6}.AST), 6, 'EVAL of S&& from its tree';
is EVAL(Q{1 S& 2}.AST).raku, all(1, 2).raku, 'EVAL of S& from its tree';
