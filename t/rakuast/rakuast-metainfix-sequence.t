use Test;

# The `S` (sequential) metaoperator is `RakuAST::MetaInfix::Sequence` around
# the operator it wraps, and `EVAL` of that tree keeps the meaning (#22668).

plan 14;

sub infix-of(Str $code) {
    my $e = $code.AST.statements[0].expression;
    $e.infix
}

for <S+ S~ S* S.. S||> -> $op {
    my $infix = infix-of("1 $op 2");
    is $infix.^name, 'RakuAST::MetaInfix::Sequence', "$op is a MetaInfix::Sequence";
}
is infix-of('1 S+ 2').infix.^name, 'RakuAST::Infix', 'it wraps the plain infix';

is infix-of('1 Sorelse 2').^name, 'RakuAST::MetaInfix::Sequence',
    'Sorelse is a list application of MetaInfix::Sequence';
is infix-of('1 + 2').^name, 'RakuAST::Infix', 'a plain infix stays plain';

is EVAL(Q{(Any Sorelse *.succ)(41)}.AST), 42,
    'EVAL of the tree keeps the metaoperator priming the whole expression';
is EVAL(Q{1 S+ 2 S* 3}.AST), 7, 'EVAL of nested S operators keeps precedence';
is EVAL(Q{(1 S.. *)(3)}.AST), 1..3, 'S.. primes a bare * after EVAL of the tree';

is Q{1 S+ 2}.AST.DEPARSE.trim, '1 S+ 2', 'DEPARSE spells the metaoperator';

my $built = RakuAST::MetaInfix::Sequence.new(RakuAST::Infix.new('+'));
is $built.infix.^name, 'RakuAST::Infix', 'the constructor takes the infix positionally';
is $built.properties.precedence, 't=', 'properties are the wrapped infix';
