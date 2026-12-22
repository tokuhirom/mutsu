use Test;

# An extended name is a `RakuAST::Name` with colonpairs (#23068).

sub name-of(Str $code) {
    $code.AST.statements.head.expression.name
}

is name-of('sub a:x { }').raku, q:to/END/.chomp, 'a bare key';
RakuAST::Name.new(
  RakuAST::Name::Part::Simple.new("a"),
  colonpairs => (
    RakuAST::ColonPair::True.new("x"),
  )
)
END

is name-of('sub a:x() { }').raku, q:to/END/.chomp, 'an empty value';
RakuAST::Name.new(
  RakuAST::Name::Part::Simple.new("a"),
  colonpairs => (
    RakuAST::ColonPair::Value.new(
      key   => "x",
      value => RakuAST::Circumfix::Parentheses.new(
        RakuAST::SemiList.new()
      )
    ),
  )
)
END

is name-of('sub A::b:x(3):y<4>() { }').raku, q:to/END/.chomp, 'several colonpairs, as written';
RakuAST::Name.new(
  RakuAST::Name::Part::Simple.new("A"),
  RakuAST::Name::Part::Simple.new("b"),
  colonpairs => (
    RakuAST::ColonPair::Value.new(
      key   => "x",
      value => RakuAST::Circumfix::Parentheses.new(
        RakuAST::SemiList.new(
          RakuAST::Statement::Expression.new(
            expression => RakuAST::IntLiteral.new(3)
          )
        )
      )
    ),
    RakuAST::ColonPair::Value.new(
      key   => "y",
      value => RakuAST::QuotedString.new(
        processors => <words val>,
        segments   => (
          RakuAST::StrLiteral.new("4"),
        )
      )
    ),
  )
)
END

is Q[sub a:x<3>($y) { }; a:x<3> 4].AST.statements[1].expression.^name,
    'RakuAST::Call::Name', 'a call of an extended name needs no parentheses';

is Q[sub f(|) { }; f(:x())].AST.statements[1].expression.args.args.head.value.raku,
    q:to/END/.chomp, 'the value of :x() holds no statement';
RakuAST::Circumfix::Parentheses.new(
  RakuAST::SemiList.new()
)
END

for Q⟦(use Test; 3)⟧, Q⟦[use Test; 3]⟧ -> $code {
    is $code.AST.statements.head.expression.semilist.statements.map(*.^name).join(' '),
        'RakuAST::Statement::Use RakuAST::Statement::Expression', "$code holds the statement";
}

is Q[sub a:x(3) { }; a:x(3)].AST.statements[1].expression.name.raku, q:to/END/.chomp,
RakuAST::Name.new(
  RakuAST::Name::Part::Simple.new("a"),
  colonpairs => (
    RakuAST::ColonPair::Value.new(
      key   => "x",
      value => RakuAST::Circumfix::Parentheses.new(
        RakuAST::SemiList.new(
          RakuAST::Statement::Expression.new(
            expression => RakuAST::IntLiteral.new(3)
          )
        )
      )
    ),
  )
)
END
    'a call keeps the value as written';
my $value = Q[sub a:x(1+2) { }; a:x(1+2)].AST.statements[1].expression.name.colonpairs.head.value;
is $value.semilist.statements.head.expression.^name, 'RakuAST::ApplyInfix', '... an expression too';

# The trees run.
is Q[sub a:x(3) { 6 }; a:x(3)].AST.EVAL, 6, 'EVAL of a call a:x(3)';
is Q[sub a:x() { 5 }; a:x()].AST.EVAL, 5, 'EVAL of a:x()';
is Q[sub a:x(3) { 6 }; a:x<3>()].AST.EVAL, 6, 'EVAL of a:x(3)';
is Q[sub a:x:y<3> { 7 }; a:x:y<3>()].AST.EVAL, 7, 'EVAL of a:x:y<3>';
is Q[class A { method a:x["b"]() { 8 } }; A.new.^methods.map(*.name).grep(/^a/).join].AST.EVAL,
    'a:x<b>', 'EVAL of a method';
is-deeply Q[(use Test; 3)].AST.EVAL, (Nil, 3), 'EVAL of (use Test; 3)';

done-testing;
