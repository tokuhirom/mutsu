use Test;

# `has @.a[3]` is a `VarDeclaration::Simple` with a `shape`, as `my @a[3]` is,
# and stays a shaped attribute when the tree is evaluated.
plan 6;

my $ast = Q[class ShapedRow { has @.a[3]; has Int @.b[2;2] is rw }].AST;
my $text = $ast.raku;
is $text.comb(/'shape' \s* '=>' \s* 'RakuAST::SemiList'/).elems, 2, 'both attributes have a shape';
nok $text.contains('Array'), 'and no made-up initializer';
my $class = $ast.EVAL;
is $class.new.a.shape, (3,), 'one dimension';
is $class.new.b.shape, (2, 2), 'two dimensions';
is $class.new(a => [1, 2, 3]).a.shape, (3,), 'a passed value takes the shape';

nok Q[class PlainRow { has @.a }].AST.raku.contains('shape'), 'an unshaped attribute has none';
