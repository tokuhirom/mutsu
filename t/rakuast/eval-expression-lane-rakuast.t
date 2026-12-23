# The RakuAST of the sources the EVAL expression lane takes (ADR-23291 D2).
# The lane runs them without building a tree, so what hands a tree out must
# still give rakudo's. The expected texts are rakudo's own output.
use Test;
use MONKEY-SEE-NO-EVAL;
use experimental :rakuast;

my @shapes =
    ('3', q:to/RAKU/.chomp, "3\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::IntLiteral.new(3)
      )
    )
    RAKU
    ('3+4', q:to/RAKU/.chomp, "3 + 4\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyInfix.new(
          left  => RakuAST::IntLiteral.new(3),
          infix => RakuAST::Infix.new("+"),
          right => RakuAST::IntLiteral.new(4)
        )
      )
    )
    RAKU
    ('3e0-4e0/5e0**6e0+7', q:to/RAKU/.chomp, "3e0 - 4e0 / 5e0 ** 6e0 + 7\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyInfix.new(
          left  => RakuAST::ApplyInfix.new(
            left  => RakuAST::NumLiteral.new(3e0),
            infix => RakuAST::Infix.new("-"),
            right => RakuAST::ApplyInfix.new(
              left  => RakuAST::NumLiteral.new(4e0),
              infix => RakuAST::Infix.new("/"),
              right => RakuAST::ApplyInfix.new(
                left  => RakuAST::NumLiteral.new(5e0),
                infix => RakuAST::Infix.new("**"),
                right => RakuAST::NumLiteral.new(6e0)
              )
            )
          ),
          infix => RakuAST::Infix.new("+"),
          right => RakuAST::IntLiteral.new(7)
        )
      )
    )
    RAKU
    ('-(1+2)*3', q:to/RAKU/.chomp, "-(1 + 2) * 3\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyInfix.new(
          left  => RakuAST::ApplyPrefix.new(
            prefix  => RakuAST::Prefix.new("-"),
            operand => RakuAST::Circumfix::Parentheses.new(
              RakuAST::SemiList.new(
                RakuAST::Statement::Expression.new(
                  expression => RakuAST::ApplyInfix.new(
                    left  => RakuAST::IntLiteral.new(1),
                    infix => RakuAST::Infix.new("+"),
                    right => RakuAST::IntLiteral.new(2)
                  )
                )
              )
            )
          ),
          infix => RakuAST::Infix.new("*"),
          right => RakuAST::IntLiteral.new(3)
        )
      )
    )
    RAKU
    ('1.5', q:to/RAKU/.chomp, "1.5\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::RatLiteral.new(1.5)
      )
    )
    RAKU
    ('3 < 4', q:to/RAKU/.chomp, "3 < 4\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyInfix.new(
          left  => RakuAST::IntLiteral.new(3),
          infix => RakuAST::Infix.new("<"),
          right => RakuAST::IntLiteral.new(4)
        )
      )
    )
    RAKU
    ('(1,2,3)', q:to/RAKU/.chomp, "(1, 2, 3)\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::Circumfix::Parentheses.new(
          RakuAST::SemiList.new(
            RakuAST::Statement::Expression.new(
              expression => RakuAST::ApplyListInfix.new(
                infix    => RakuAST::Infix.new(","),
                operands => (
                  RakuAST::IntLiteral.new(1),
                  RakuAST::IntLiteral.new(2),
                  RakuAST::IntLiteral.new(3),
                )
              )
            )
          )
        )
      )
    )
    RAKU
    ('+^5', q:to/RAKU/.chomp, "+^5\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyPrefix.new(
          prefix  => RakuAST::Prefix.new("+^"),
          operand => RakuAST::IntLiteral.new(5)
        )
      )
    )
    RAKU
    ('1 <=> 2', q:to/RAKU/.chomp, "1 <=> 2\n"),
    RakuAST::StatementList.new(
      RakuAST::Statement::Expression.new(
        expression => RakuAST::ApplyInfix.new(
          left  => RakuAST::IntLiteral.new(1),
          infix => RakuAST::Infix.new("<=>"),
          right => RakuAST::IntLiteral.new(2)
        )
      )
    )
    RAKU
;

plan 4 * @shapes;

for @shapes -> ($source, $raku, $deparsed) {
    is $source.AST.raku, $raku, "$source: .AST.raku";
    is $source.AST.DEPARSE, $deparsed, "$source: .DEPARSE";
    my $value = $source.EVAL;
    is-deeply $source.AST.EVAL, $value, "$source: the tree and the string EVAL alike";
    is $source.AST.raku, $raku, "$source: .AST.raku after the EVAL";
}
