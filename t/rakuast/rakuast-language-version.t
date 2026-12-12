use v6.e.PREVIEW;
use Test;

# `use v6.X` is a statement of its own (#21127): the `.AST` view gives
# `RakuAST::Statement::LanguageVersion`, a hand-built one evaluates, and the
# revision it names is in effect for the code after it.

plan 7;

{
    my $ast = Q[use v6.e.PREVIEW; 42].AST;
    isa-ok $ast.statements[0], RakuAST::Statement::LanguageVersion,
        'use v6.e.PREVIEW reads back as a LanguageVersion';
    is EVAL($ast), 42, 'the round-tripped unit evaluates';
}

{
    my $ast = RakuAST::StatementList.new(
        RakuAST::Statement::LanguageVersion.new(v6.d),
        RakuAST::Statement::Expression.new(expression => RakuAST::IntLiteral.new(7)),
    );
    is EVAL($ast), 7, 'a hand-built LanguageVersion statement evaluates';
}

is EVAL('use v6.e.PREVIEW; nano ~~ Int'), True,
    'a 6.e routine is there after use v6.e.PREVIEW';
is EVAL('nano ~~ Int'), True, 'an EVAL in a 6.e unit knows nano as a routine';
lives-ok { EVAL 'use v6.d' }, 'a unit holding only the version statement runs';
is EVAL('use v6; 1 + 1'), 2, 'use v6 alone is no module load';
